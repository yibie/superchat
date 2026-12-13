;;; superchat-lint.el --- The checks of a file edit or write just saved -*- lexical-binding: t; -*-

;;; Commentary:
;; A mistake the model makes in a file is cheapest to fix in the same round
;; it was made.  After `edit' or `write' saves a file, the checks here run
;; on it and what they find is added to the tool's result, so the model sees
;; it at once.  Two checks are built in; a person or a project adds more to
;; `superchat-lint-functions', `superchat-lint-command' making one of a
;; shell command.  A lint never refuses a change: it only reports.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'superchat)

(defvar superchat-lint-functions nil
  "Functions called in the buffer of a file `edit' or `write' just saved,
with the file name.  Each returns nil, or one or more lines that say what is
wrong, which the tool's result shows.  `superchat-lint-command' makes one.")

(defvar superchat-lint-project-command nil
  "A shell command a project runs after `edit' or `write' saves one of its
files, or nil.  Set in the project's `.dir-locals.el', run in that file's
directory; see `superchat-lint-check'.  Not safe as a local variable: it
runs the project's code, so the person accepts its value once.")

(defvar superchat-lint-seconds 20
  "Seconds a command of `superchat-lint-command' may take before it is stopped.")

(defun superchat-lint--parens ()
  "In an Emacs Lisp buffer, where its brackets or strings do not balance."
  (when (derived-mode-p 'emacs-lisp-mode 'lisp-data-mode)
    (save-excursion
      (condition-case nil
          (progn (check-parens) nil)
        (error (format "Unbalanced parentheses or an unclosed string near line %d"
                       (line-number-at-pos)))))))

(defun superchat-lint--characters ()
  "Lines holding a character rarely meant in a file: a control character, a
private-use one, or the replacement character."
  (save-excursion
    (goto-char (point-min))
    (let (found)
      (while (and (< (length found) 3)
                  (re-search-forward
                   (rx (any (0 . 8) 11 (14 . 31) 127 (#xE000 . #xF8FF) #xFFFD)) nil t))
        (push (format "Line %d holds the character U+%04X, rarely meant (a control, private-use or replacement character)"
                      (line-number-at-pos) (char-before))
              found))
      (and found (string-join (nreverse found) "\n")))))

(defvar superchat-lint--async (make-hash-table :test #'eq :weakness 'key)
  "Check functions made by `superchat-lint-command', which accept ON-DONE.")

(defun superchat-lint--lines (text)
  "Prefix each non-empty line of TEXT with \"Lint: \"."
  (when (and (stringp text) (not (string-empty-p (string-trim text))))
    (mapcar (lambda (l) (concat "Lint: " l)) (split-string (string-trim text) "\n" t))))

(defun superchat-lint--error (check err)
  "Format ERR signalled by CHECK as a Lint line."
  (format "the check %s failed: %s"
          (if (symbolp check) check "(a function)") (error-message-string err)))

(defun superchat-lint-check (file &optional on-done)
  "What the checks find in the current buffer, just saved to FILE: a list of
lines, each starting with \"Lint: \"; nil when nothing is wrong.  A check that
signals is reported, not raised.  With ON-DONE, command checks run
asynchronously and ON-DONE is called once with the lines; return a stop
function, or nil when all checks finished synchronously."
  (let* ((buf (current-buffer)) (buf-dir default-directory)
         (proj superchat-lint-project-command)
         (proj-dir (and proj (or (locate-dominating-file file ".dir-locals.el") buf-dir)))
         (checks (append (list (lambda (_) (superchat-lint--parens))
                               (lambda (_) (superchat-lint--characters)))
                         (and proj (list (cons proj-dir (superchat-lint-command "" proj))))
                         (mapcar (lambda (fn)
                                   (if (gethash fn superchat-lint--async) (cons buf-dir fn) fn))
                                 superchat-lint-functions)))
         found stopped stop)
    (cl-labels
        ((add (text) (dolist (l (superchat-lint--lines text)) (push l found)))
         (step (rest)
           (cond
            (stopped nil)
            ((null rest) (let ((res (nreverse found)))
                           (if on-done (progn (funcall on-done res) nil) res)))
            ((and on-done (consp (car rest)))
             (let* ((item (car rest)) (default-directory (car item)) (fn (cdr item))
                    (next (cdr rest)) done)
               (condition-case err
                   (setq stop (funcall fn file
                                       (lambda (text)
                                         (unless (or stopped done)
                                           (setq done t) (add text) (step next)))))
                 (error (add (superchat-lint--error fn err)) (step next)))))
            (t (let* ((item (car rest)) (fn (if (consp item) (cdr item) item)))
                 (add (condition-case err
                          (if (consp item)
                              (let ((default-directory (car item))) (funcall fn file))
                            (if (buffer-live-p buf)
                                (with-current-buffer buf (funcall fn file))
                              (funcall fn file)))
                        (error (superchat-lint--error fn err))))
                 (step (cdr rest)))))))
      (let ((res (step checks)))
        (if on-done (when stop (lambda () (setq stopped t) (when stop (funcall stop)))) res)))))

(defun superchat-lint--result (line proc out timed-out)
  "Result string for lint command LINE from PROC and buffer OUT, or nil."
  (cond
   (timed-out (format "%s: stopped after %d seconds" line superchat-lint-seconds))
   ((/= (process-exit-status proc) 0)
    (with-current-buffer out
      (let ((lines (split-string (string-trim (buffer-string)) "\n" t)))
        (format "%s exited %d:\n%s" line (process-exit-status proc)
                (string-join (last lines 10) "\n")))))))

(defun superchat-lint-command (pattern command)
  "A check for `superchat-lint-functions': for a saved file whose name
matches the regexp PATTERN, run the shell COMMAND in `default-directory',
\"%s\" in it replaced by the file's name, quoted.  When it exits with a
status other than 0, the check says so with the last 10 lines of its output;
it is stopped after `superchat-lint-seconds'."
  (let ((fn
         (lambda (file &optional on-done)
           (if (not (string-match-p pattern file))
               (progn (when on-done (funcall on-done nil)) nil)
             (let* ((line (string-replace "%s" (shell-quote-argument file) command))
                    (out (generate-new-buffer " *superchat-lint*"))
                    (cmd (list shell-file-name shell-command-switch line))
                    ended timer proc)
               (cl-flet ((end (why)
                           (unless ended
                             (setq ended t)
                             (when timer (cancel-timer timer))
                             (when (process-live-p proc) (delete-process proc))
                             (let ((res (unless (eq why 'stop)
                                          (superchat-lint--result line proc out (eq why 'timeout)))))
                               (when (buffer-live-p out) (kill-buffer out))
                               (if on-done (unless (eq why 'stop) (funcall on-done res)) res)))))
                 (condition-case err
                     (setq proc (make-process
                                 :name "superchat-lint" :buffer out :noquery t
                                 :command cmd :connection-type 'pipe
                                 :sentinel (if on-done
                                               (lambda (p _) (unless (process-live-p p) (end nil)))
                                             #'ignore)))
                   (error (kill-buffer out) (signal (car err) (cdr err))))
                 (if on-done
                     (progn
                       (setq timer (run-at-time superchat-lint-seconds nil (lambda () (end 'timeout))))
                       (lambda () (end 'stop)))
                   (unwind-protect
                       (let ((deadline (+ (float-time) superchat-lint-seconds)))
                         (while (and (process-live-p proc) (< (float-time) deadline))
                           (accept-process-output proc 0.1))
                         (end (if (process-live-p proc) 'timeout nil)))
                     (when (process-live-p proc) (delete-process proc))
                     (when (buffer-live-p out) (kill-buffer out))))))))))
    (puthash fn t superchat-lint--async)
    fn))

(provide 'superchat-lint)
;;; superchat-lint.el ends here
