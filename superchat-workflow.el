;;; superchat-workflow.el --- An Org file of steps run in order -*- lexical-binding: t; -*-

;;; Commentary:
;; A workflow is written by a person, not learned: each top-level heading of
;; an Org file is a step, run after the one before, on one new timeline.  A
;; prompt step is a run; a step whose body has a source block is Lisp or a
;; shell command, run with the person's rights and so asked for once first.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'superchat)
(require 'superchat-tape)
(require 'superchat-permission)
(require 'superchat-tools)
(require 'superchat-agent)

(defvar superchat-workflow-fixes 3
  "How many times a model fixes a step tagged `fix' before the step fails.")

(defun superchat-workflow--directory ()
  "The directory of the workflows."
  (expand-file-name "workflows/" superchat-directory))

(defun superchat-workflow--description (file)
  "The `#+description:' line of FILE, or nil."
  (with-temp-buffer
    (insert-file-contents file)
    (when (re-search-forward "^#\\+description:[ \t]*\\(.*\\)$" nil t)
      (string-trim (match-string 1)))))

(defun superchat-workflow-list ()
  "The workflows, by name: each `(:name :description :file)'."
  (let ((dir (superchat-workflow--directory)))
    (when (file-directory-p dir)
      (mapcar (lambda (file)
                (list :name (file-name-base file)
                      :description (superchat-workflow--description file)
                      :file file))
              (directory-files dir t "\\`[^.].*\\.org\\'")))))

(defun superchat-workflow--file (workflow)
  "The file of WORKFLOW, a name or a file."
  (let ((named (expand-file-name (concat workflow ".org")
                                 (superchat-workflow--directory))))
    (cond ((and (not (string-match-p "/" workflow)) (file-exists-p named)) named)
          ((and (string-suffix-p ".org" workflow) (file-exists-p workflow))
           (expand-file-name workflow))
          (t (user-error "No workflow %s" workflow)))))

(defun superchat-workflow--kind (language)
  "The kind of a step whose source block is in LANGUAGE."
  (pcase (downcase language)
    ((or "emacs-lisp" "elisp") 'lisp)
    ((or "sh" "bash" "shell") 'shell)
    (_ (error "Workflow step in %s: only emacs-lisp and sh run" language))))

(defun superchat-workflow--step (heading body)
  "The step of a top-level HEADING with BODY, the text under it."
  (let ((title heading) model file)
    (when (string-match "\\`@\\(\\S-+\\)\\s-+" title)
      (setq model (match-string 1 title) title (substring title (match-end 0))))
    (when (string-match "\\`#\\(\\S-+\\)\\s-+" title)
      (setq file (match-string 1 title) title (substring title (match-end 0))))
    (if (string-match (concat "^[ \t]*#\\+begin_src[ \t]+\\(\\S-+\\)[^\n]*\n"
                              "\\(\\(?:.\\|\n\\)*?\\)\\(?:^[ \t]*\\)#\\+end_src")
                      body)
        (list :kind (superchat-workflow--kind (match-string 1 body))
              :code (match-string 2 body) :title title :model model)
      (let ((text (string-trim
                   (replace-regexp-in-string
                    "^[ \t]*:PROPERTIES:[ \t]*\n\\(?:.*\n\\)*?[ \t]*:END:[ \t]*\n?" ""
                    body))))
        (list :kind 'prompt :title title :model model :file file
              :text (if (string-empty-p text) title (concat title "\n\n" text)))))))

(declare-function org-get-heading "org")
(declare-function org-get-tags "org")

(defun superchat-workflow-steps (file)
  "The steps of the Org FILE, in order."
  (require 'org)
  (with-temp-buffer
    (insert-file-contents file)
    (delay-mode-hooks (org-mode))
    (goto-char (point-min))
    (let (steps)
      (while (re-search-forward "^\\* " nil t)
        (beginning-of-line)
        (let ((heading (org-get-heading t t t t))
              (tags (org-get-tags nil t))
              (start (line-beginning-position 2))
              (end (save-excursion
                     (forward-line 1)
                     (if (re-search-forward "^\\* " nil t)
                         (line-beginning-position)
                       (point-max)))))
          (unless (member "skip" tags)
            (let ((step (superchat-workflow--step
                         (string-trim heading)
                         (buffer-substring-no-properties start end))))
              (when (member "fix" tags)
                (unless (eq (plist-get step :kind) 'shell)
                  (error "Workflow step %s: only a shell step is fixed"
                         (plist-get step :title)))
                (setq step (plist-put step :fix t)))
              (push step steps)))
          (goto-char end)))
      (nreverse steps))))

(defun superchat-workflow--fill (text input outputs)
  "TEXT with its variables filled: INPUT, and OUTPUTS, those so far in order."
  (replace-regexp-in-string
   "\\$\\(step\\([0-9]+\\)\\|[a-z]+\\)"
   (lambda (match)
     (let ((n (match-string 2 match)))
       (pcase (match-string 1 match)
         ("input" (or input ""))
         ("result" (or (car (last outputs)) ""))
         ("date" (format-time-string "%F"))
         ((guard (and n (> (string-to-number n) 0)))
          (or (nth (1- (string-to-number n)) outputs) match))
         (_ match))))
   text t t))

(defun superchat-workflow--values (input outputs)
  "The variables of a code step, `(NAME . VALUE)', from INPUT and OUTPUTS."
  (append (list (cons "input" (or input ""))
                (cons "result" (or (car (last outputs)) ""))
                (cons "date" (format-time-string "%F")))
          (seq-map-indexed (lambda (out i) (cons (format "step%d" (1+ i)) out))
                           outputs)))

(defun superchat-workflow--prompt (step input outputs)
  "The text of the prompt STEP, with INPUT, OUTPUTS and its file filled in."
  (let ((text (superchat-workflow--fill (plist-get step :text) input outputs))
        (file (plist-get step :file)))
    (if (not file)
        text
      (concat text "\n\nFile " file ":\n"
              (with-temp-buffer
                (insert-file-contents (expand-file-name file))
                (buffer-string))))))

(defun superchat-workflow--shell (code values directory done)
  "Run CODE with `shell-file-name' in DIRECTORY, VALUES in its environment.
Only `input', `result', `date' and the `stepN' CODE names go in.  Call DONE
with output, error and, when it exited, its status; return a function that
kills it."
  (let* ((buffer (generate-new-buffer " *superchat-workflow*"))
         (default-directory directory)
         (process-environment
          (append (mapcar (lambda (v) (concat (car v) "=" (cdr v)))
                          (seq-filter
                           (lambda (v) (or (not (string-prefix-p "step" (car v)))
                                           (string-match-p
                                            (concat (car v) "\\([^0-9]\\|\\'\\)") code)))
                           values))
                  process-environment))
         timer timed-out
         (process
          (make-process
           :name "superchat-workflow" :buffer buffer :noquery t
           :command (list shell-file-name shell-command-switch code)
           :connection-type 'pipe
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (when timer (cancel-timer timer))
               (let ((out (if (buffer-live-p buffer)
                              (with-current-buffer buffer (buffer-string))
                            ""))
                     (status (process-exit-status process)))
                 (when (buffer-live-p buffer) (kill-buffer buffer))
                 (cond (timed-out
                        (funcall done nil (format "%sStopped after %s seconds."
                                                  out superchat-shell-seconds)))
                       ((and (eq (process-status process) 'exit) (zerop status))
                        (funcall done out nil))
                       (t (funcall done nil (format "%s[exit status %s]" out status)
                                   (and (eq (process-status process) 'exit) status))))))))))
    (setq timer (run-at-time superchat-shell-seconds nil
                             (lambda () (when (process-live-p process)
                                          (setq timed-out t)
                                          (kill-process process)))))
    (lambda () (when (process-live-p process) (kill-process process)))))

(defun superchat-workflow--lisp (code values)
  "The output of CODE, read and evaluated with VALUES bound lexically.
A string is its output as it is, another value printed with `prin1'.  C-g
interrupts it also from a process sentinel or a timer."
  (let ((value (let ((inhibit-quit nil))
                 (eval (car (read-from-string (concat "(progn " code "\n)")))
                       (mapcar (lambda (v) (cons (intern (car v)) (cdr v))) values)))))
    (if (stringp value) value (prin1-to-string value))))

(defun superchat-workflow--allowed (file steps tape unattended)
  "Non-nil when the code of STEPS of FILE may run; asks on TAPE once."
  (let ((code (seq-filter (lambda (s) (not (eq (plist-get s :kind) 'prompt)))
                          steps)))
    (or (null code)
        (and (not unattended)
             (memq (superchat-permission-ask
                    "workflow"
                    (concat "Workflow " (abbreviate-file-name file)
                            " runs this code with your rights, in no sandbox:\n"
                            (mapconcat (lambda (s) (string-trim (plist-get s :code)))
                                       code "\n---\n"))
                    tape)
                   '(allow always))))))

(defvar superchat-workflow--stops nil
  "Alist of a running workflow's timeline and the function that stops it.")

(defun superchat-workflow-stop (tape)
  "Stop the workflow running on TAPE; it ends `cancelled'."
  (let ((stop (cdr (assoc tape superchat-workflow--stops))))
    (when stop (funcall stop))))

(defun superchat-workflow--go (file steps input tape scope outputs unattended on-done)
  "Run on TAPE in SCOPE the STEPS of FILE on INPUT after those with OUTPUTS."
  (let ((directory (file-name-directory file))
        (n (length outputs)) (fixes 0) (ended nil) (kill nil))
    (cl-labels
        ((finish (result)
           (unless ended
             (setq ended t
                   superchat-workflow--stops (assoc-delete-all tape superchat-workflow--stops))
             (unwind-protect
                 (superchat-tape-append
                  tape 'event
                  (pcase (plist-get result :status)
                    ('done (format "Workflow %s done." (file-name-base file)))
                    ('refused (format "Workflow %s was not allowed to run." (file-name-base file)))
                    ('cancelled (format "Workflow %s was cancelled." (file-name-base file)))
                    (_ (format "Workflow %s failed at step %d: %s" (file-name-base file)
                               (plist-get result :step) (plist-get result :error))))
                  :data (list :type "workflow" :status (symbol-name (plist-get result :status)))
                  :scope scope)
               (when on-done (funcall on-done result)))))
         (fail (text) (finish (list :status 'failed :step n :error text)))
         (output (text)
           (unless ended
             (setq text (or text "") outputs (append outputs (list text)))
             (superchat-tape-append
              tape 'event (format "Workflow step %d: %s" n (truncate-string-to-width text 200))
              :data (list :type "workflow" :step n :output text) :scope scope)
             (next)))
         (run-done (run then)
           (cond ((plist-get run :paused) (fail "the run paused at its round limit"))
                 ((eq (plist-get run :status) 'done) (funcall then (plist-get run :text)))
                 (t (fail (or (plist-get run :error)
                              (format "the run ended %s" (plist-get run :status)))))))
         (ask (step text then)
           (setq kill nil)
           (superchat-run tape text :scope scope :model (plist-get step :model)
                          :unattended unattended :tools '(except "run_workflow")
                          :on-done (lambda (run) (unless ended (run-done run then)))))
         (fix (step err)
           (setq fixes (1+ fixes))
           (ask step (format (concat "Step %d of a workflow, the check below, exited 1. Fix"
                                     " the work so that it passes; do not change the check."
                                     "\n#+begin_src sh\n%s#+end_src\nThe end of its output:\n%s")
                             n (plist-get step :code)
                             (substring err (max 0 (- (length err) superchat-tool-max-chars))))
                (lambda (_) (begin step))))
         (start (step)
           (let ((default-directory directory)
                 (values (superchat-workflow--values input outputs)))
             (pcase (plist-get step :kind)
               ('prompt
                (ask step (superchat-workflow--prompt step input outputs) #'output))
               ('lisp
                (setq kill nil)
                (output (superchat-workflow--lisp (plist-get step :code) values)))
               ('shell
                (setq kill (superchat-workflow--shell
                            (plist-get step :code) values directory
                            (lambda (out err &optional status)
                              (cond (ended nil)
                                    ((not err) (output out))
                                    ((and (eql status 1) (plist-get step :fix)
                                          (< fixes superchat-workflow-fixes))
                                     (fix step err))
                                    (t (fail err))))))))))
         (begin (step)
           (condition-case err (start step)
             (quit (fail "Quit"))
             (error (fail (error-message-string err)))))
         (next ()
           (cond (ended nil)
                 ((>= n (length steps))
                  (finish (list :status 'done :output (car (last outputs)))))
                 (t (setq n (1+ n) fixes 0)
                    (begin (nth (1- n) steps))))))
      ;; It ends before the step is stopped, so the step's own end is ignored.
      (push (cons tape (lambda ()
                         (unless ended
                           (let ((k kill))
                             (finish (list :status 'cancelled))
                             (cond (k (funcall k))
                                   ((superchat-run-active tape) (superchat-cancel tape)))))))
            superchat-workflow--stops)
      (if (condition-case nil (superchat-workflow--allowed file (nthcdr n steps) tape unattended)
            (quit nil))
          (next)
        (finish (list :status 'refused))))
    tape))

(cl-defun superchat-workflow-run (workflow input &key scope unattended on-done)
  "Run WORKFLOW, a name or an Org file, on INPUT; return its new timeline.
SCOPE is the timeline's, else that of `default-directory'.  ON-DONE
gets `(:status done :output OUT)', `(:status failed :step N :error
TEXT)', `(:status refused)' or `(:status cancelled)'."
  (let* ((file (superchat-workflow--file workflow))
         (steps (superchat-workflow-steps file))
         (tape (superchat-tape-new-name))
         (scope (or scope (superchat-tape-scope-of default-directory))))
    (unless steps (user-error "Workflow %s has no steps" (file-name-base file)))
    (superchat-tape-append tape 'event (format "Workflow %s started." (file-name-base file))
                           :data (list :type "workflow" :file file :input (or input ""))
                           :scope scope)
    (superchat-workflow--go file steps input tape scope nil unattended on-done)))

(defun superchat-workflow--state (tape)
  "The start event of the workflow last started on TAPE and the outputs since.
Nil when there is none or it ended `done'."
  (let* ((events (seq-filter (lambda (e) (equal (plist-get (plist-get e :data) :type) "workflow"))
                             (superchat-tape-entries :tape tape :kinds '(event))))
         (start (car (last (seq-filter (lambda (e) (plist-get (plist-get e :data) :file))
                                       events))))
         (after (mapcar (lambda (e) (plist-get e :data)) (cdr (memq start events)))))
    (and start
         (not (equal (plist-get (car (last (seq-filter (lambda (d) (plist-get d :status)) after)))
                                :status)
                     "done"))
         (cons start (delq nil (mapcar (lambda (d) (plist-get d :output)) after))))))

(cl-defun superchat-workflow-resume (tape &key unattended on-done)
  "Run on the workflow of TAPE from its first step with no output; return TAPE.
ON-DONE as for `superchat-workflow-run'."
  (let* ((state (superchat-workflow--state tape))
         (data (plist-get (car state) :data))
         (file (plist-get data :file)))
    (cond ((not state) (user-error "No workflow to resume on %s" tape))
          ((or (assoc tape superchat-workflow--stops) (superchat-run-active tape))
           (user-error "Timeline %s is busy" tape))
          ((superchat-question tape) (user-error "Answer the question on %s first" tape)))
    (superchat-workflow--go file (superchat-workflow-steps file) (plist-get data :input) tape
                            (plist-get (car state) :scope) (cdr state) unattended on-done)))

;;;###autoload
(defun superchat-workflow-run-file (file input)
  "Run the Org FILE as a workflow on INPUT and show how it ended."
  (interactive (list (read-file-name "Workflow file: " nil nil t)
                     (read-string "Input: ")))
  (superchat-workflow-run
   (expand-file-name file) input
   :on-done (lambda (result)
              (message "Workflow %s: %s" (file-name-base file)
                       (pcase (plist-get result :status)
                         ('done (truncate-string-to-width
                                 (or (plist-get result :output) "") 200))
                         ('refused "not allowed to run")
                         ('cancelled "cancelled")
                         (_ (format "failed at step %d: %s" (plist-get result :step)
                                    (plist-get result :error))))))))

(superchat-tool-define
 "run_workflow" :class 'exec :async t
 :description
 (lambda ()
   (concat "Run a workflow the person wrote, by name, on an input; answers with its last output. Workflows:"
           (or (mapconcat (lambda (w) (format "\n- %s: %s" (plist-get w :name)
                                              (or (plist-get w :description) "")))
                          (superchat-workflow-list) "")
               "")))
 :args '((:name "name" :type string :description "The workflow's name" :required t)
         (:name "input" :type string :description "Its input, $input in its steps"))
 :function
 (lambda (args done)
   (let ((name (plist-get args :name)))
     (unless (seq-find (lambda (w) (equal (plist-get w :name) name))
                       (superchat-workflow-list))
       (error "No workflow named %s" name))
     (let ((tape (superchat-workflow-run
                  name (plist-get args :input)
                  :scope (and superchat-tool-tape
                              (plist-get (car (superchat-tape-entries
                                               :tape superchat-tool-tape :limit 1))
                                         :scope))
                  :on-done
                  (lambda (result)
                    (pcase (plist-get result :status)
                      ('done (funcall done (or (plist-get result :output) "")))
                      ('refused (funcall done nil "The person did not allow this workflow's code to run."))
                      ('cancelled (funcall done nil "The workflow was cancelled."))
                      (_ (funcall done nil (format "Step %d failed: %s" (plist-get result :step)
                                                   (plist-get result :error)))))))))
       (lambda () (superchat-workflow-stop tape))))))

(provide 'superchat-workflow)
;;; superchat-workflow.el ends here
