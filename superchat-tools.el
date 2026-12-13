;;; superchat-tools.el --- The tool registry and the built-in tools -*- lexical-binding: t; -*-

;;; Commentary:
;; A tool's function takes one plist and returns a string or signals; an
;; asynchronous tool takes a DONE function too.  `superchat-tool-call' is the
;; only place a tool's error is caught.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'superchat)
(require 'superchat-tape)
(require 'superchat-permission)
(require 'superchat-lint)

(defvar superchat-tools--registry (make-hash-table :test #'equal)
  "Tool name to its plist (:description :args :class :function :async).")

(defvar superchat-tools--always (make-hash-table :test #'equal)
  "(TIMELINE . TOOL-NAME) to t once the user answered `always'.
Not on the Tape: it lasts until Emacs exits.")

(defvar superchat-tool-tape nil
  "The timeline of the tool call being run, for a tool that needs it.")

(defvar superchat-tool-defer-default nil
  "The `:deferred' of a tool defined without one; a plugin's ENABLE runs with
it t, so its tools wait to be loaded.")

(cl-defun superchat-tool-define (name &key description args class function async skill
                                      (deferred superchat-tool-defer-default))
  "Define tool NAME, replacing any tool of that name.
DEFERRED: the tool is offered only once `load_tools' loaded it on a timeline;
until then the system prompt lists its name and first sentence.
DESCRIPTION is a string or a function of no arguments returning one.
ARGS is a list of (:name S :type T :description S :required BOOL), T being
string, number or boolean.
CLASS is `read', `write' or `exec'.  FUNCTION takes one plist, returns a string.
With ASYNC, FUNCTION takes the plist and DONE and returns at once, nothing or a
function that stops the work; DONE is called once with the result string, or
as (funcall DONE nil MESSAGE) for an error.  SKILL names the skill whose
interface the tool is: `load_tools' of that name loads it, and the catalog
leaves it out."
  (unless (memq class '(read write exec))
    (error "Tool %s: class must be read, write or exec, not %S" name class))
  (puthash name (list :description description :args args :class class :function function
                :async async :deferred deferred :skill skill)
           superchat-tools--registry))

(defun superchat-tool-loaded (tape)
  "The names of the deferred tools `load_tools' loaded on timeline TAPE."
  (delete-dups (cl-loop for e in (superchat-tape-entries :tape tape :kinds '(event))
                        when (equal (plist-get (plist-get e :data) :type) "load")
                        append (plist-get (plist-get e :data) :tools))))

(defun superchat-tool-offered (tape &optional except)
  "The names of the tools a request of timeline TAPE offers: those not
deferred, and those loaded on TAPE, but EXCEPT."
  (let ((loaded (superchat-tool-loaded tape)))
    (cl-loop for name in (hash-table-keys superchat-tools--registry)
             unless (or (member name except)
                        (and (plist-get (gethash name superchat-tools--registry) :deferred)
                             (not (member name loaded))))
             collect name)))

(defun superchat-tools--first-sentence (tool)
  "The first sentence of TOOL's description."
  (let ((text (plist-get tool :description)))
    (setq text (if (functionp text) (funcall text) (or text "")))
    (if (string-match "\\`\\(.*?[.!?]\\)\\(?:[ \n]\\|\\'\\)" text) (match-string 1 text) text)))

(defun superchat-tool-catalog (tape)
  "The system prompt's list of the deferred tools not loaded on TAPE, or nil."
  (let ((loaded (superchat-tool-loaded tape)))
    (when-let* ((names (sort (cl-loop for name being the hash-keys of superchat-tools--registry
                                      using (hash-values tool)
                                      when (and (plist-get tool :deferred) (not (plist-get tool :skill))
                                                (not (member name loaded)))
                                      collect name)
                             #'string<)))
      (concat "More tools, offered once you load them with load_tools:\n"
              (mapconcat (lambda (name)
                           (format "- %s: %s" name (superchat-tools--first-sentence
                                                    (gethash name superchat-tools--registry))))
                         names "\n")))))

(defun superchat-tool-skill-tools (&optional skill)
  "The names of the tools of SKILL's interface, sorted; of every skill with none."
  (sort (cl-loop for name being the hash-keys of superchat-tools--registry using (hash-values tool)
                 when (and (plist-get tool :skill) (or (null skill) (equal skill (plist-get tool :skill))))
                 collect name)
        #'string<))

(defun superchat-tool-remove (name)
  "Remove tool NAME."
  (remhash name superchat-tools--registry))

(defun superchat-tools--get (name)
  "The definition of tool NAME, or an error."
  (or (gethash name superchat-tools--registry) (error "Unknown tool: %s" name)))

(defun superchat-tool-specs (&optional names)
  "Specs for `superchat-llm-request' of the tools in NAMES, default all."
  (mapcar (lambda (name)
            (let* ((tool (superchat-tools--get name))
                   (description (plist-get tool :description)))
              (list :name name
                    :description (if (functionp description) (funcall description) description)
                    :args (plist-get tool :args))))
          (or names (hash-table-keys superchat-tools--registry))))

(defun superchat-tools--cut (text)
  "TEXT, cut to `superchat-tool-max-chars' with a note of what was left out."
  (if (<= (length text) superchat-tool-max-chars)
      text
    (format "%s\n[%d characters left out]" (substring text 0 superchat-tool-max-chars)
            (- (length text) superchat-tool-max-chars))))

(defun superchat-tools--summary (args)
  "One short line for the user: the ARGS of a call.  The question names the
tool itself."
  (let ((text (format "%S" args)))
    (if (> (length text) 200) (concat (substring text 0 200) "...") text)))

(defun superchat-tools--reads (tool args)
  "The files and directories a call of TOOL with ARGS reads: its path, the
project when the path is left out, and the file of a buffer it names.
A path is expanded as the tool expands it, so what is checked is what is read."
  (delq nil
        (list (when (and (cl-some (lambda (a) (equal (plist-get a :name) "path"))
                                  (plist-get tool :args))
                         ;; A call that names a buffer reads no default path.
                         (not (and (plist-get args :buffer) (not (plist-get args :path)))))
                (superchat-tools--path (let ((path (plist-get args :path)))
                                         (if (stringp path) path "."))))
              (when-let* ((name (plist-get args :buffer)) ((stringp name))
                          (buffer (get-buffer name)))
                (buffer-file-name buffer)))))

(defvar superchat-tools--loose nil
  "Non-nil while a call of a timeline with no working directory runs.")

(defun superchat-tools--outside-p (scope tool args)
  "Non-nil when a call of TOOL with ARGS reads outside SCOPE and outside
`superchat-directory', where the skills the system prompt offers are.  Links
are resolved first; \"home\" is no project, so only `superchat-directory' is
inside it."
  (cl-some (lambda (file)
             (not (or (file-in-directory-p file superchat-directory)
                      (and (not (equal scope "home")) (file-in-directory-p file scope)))))
           (superchat-tools--reads tool args)))

(defun superchat-tools--permit (tape call tool args scope)
  "Decide whether CALL may run; append the permission event when the user
was asked now or the call is denied.  Return nil to run, `later' when the
question waits, or the text that says why not.  A read outside SCOPE is
decided as a write: the user agrees to it first."
  (let* ((name (plist-get call :name))
         (class (if (and (eq (plist-get tool :class) 'read)
                         (superchat-tools--outside-p scope tool args))
                    'write
                  (plist-get tool :class)))
         (decision (superchat-permission-decide tape class))
         (key (cons tape name))
         (asked nil)
         (answer (cond ((not (eq decision 'ask)) decision)
                       ((gethash key superchat-tools--always) 'always)
                       ((superchat-permission-answered tape (plist-get call :id)))
                       (t (setq asked t)
                          (superchat-permission-ask name (superchat-tools--summary args) tape))))
         (allowed (memq answer '(allow always))))
    (when (eq answer 'always) (puthash key t superchat-tools--always))
    ;; An "always" given earlier or an answer already on the Tape asks nobody:
    ;; an event for each such call would only crowd the Tape.
    (when (and (not (eq answer 'later)) (or asked (not allowed)))
      (superchat-tape-append
       tape 'event (format "%s (%s%s): %s -> %s" name (plist-get tool :class)
                           (if (eq class (plist-get tool :class)) "" ", outside the project")
                           decision (if allowed "allowed" "denied"))
       :data (list :type "permission" :tool name :decision (symbol-name decision)
                   :allowed (and allowed t))))
    (cond
     ((eq answer 'later) 'later)
     ((not allowed)
      (format "Permission denied: %s is a %s tool%s and the level is %s."
              name (plist-get tool :class)
              (if (eq class (plist-get tool :class)) "" ", used outside the project")
              (superchat-permission-level tape))))))

(defvar superchat-tools--running nil
  "Non-nil while a tool's function runs; not while the person is asked.")

(defun superchat-tools--start (tape call finish cancelled)
  "Start CALL for timeline TAPE.  FINISH is called with (TEXT ERRORP) once.
CANCELLED is nil or a function that says whether the caller gave up while the
user was asked.  Return the tool's stop function or nil.  May signal."
  (let* ((name (plist-get call :name))
         (args (plist-get call :args))
         (tool (superchat-tools--get name))
         (missing (cl-remove-if (lambda (a) (plist-member args (intern (concat ":" (plist-get a :name)))))
                                (cl-remove-if-not (lambda (a) (plist-get a :required))
                                                  (plist-get tool :args))))
         (scope (plist-get (car (superchat-tape-entries :tape tape :limit 1 :newest t)) :scope))
         (directory (superchat-tape-directory tape))
         (superchat-tools--loose (not directory))
         ;; A process made by the tool takes its directory from here.
         (default-directory (or directory (superchat-tools-scratch tape)))
         (superchat-tool-tape tape)
         (why (unless missing (superchat-tools--permit tape call tool args scope))))
    (cond
     ((eq why 'later) (funcall finish 'later nil) nil)
     (missing (funcall finish (format "Missing required argument: %s"
                                      (mapconcat (lambda (a) (plist-get a :name)) missing ", "))
                       t)
              nil)
     (why (funcall finish why t) nil)
     ((and cancelled (funcall cancelled)) (funcall finish "Cancelled." t) nil)
     (t
      (let ((done (lambda (value &optional message)
                    (cond (message (funcall finish (format "Error: %s" message) t))
                          ((stringp value) (funcall finish value nil))
                          (t (funcall finish (format "Error: tool %s returned %S, not a string"
                                                     name value)
                                      t))))))
        (if (plist-get tool :async)
            (let ((stop (let ((superchat-tools--running t))
                          (funcall (plist-get tool :function) args done))))
              (and (functionp stop) stop))
          (funcall done (let ((superchat-tools--running t))
                          (funcall (plist-get tool :function) args)))
          nil))))))

;;; Rework: the person changing what a tool changed

(defconst superchat-tools--rework-seconds 86400
  "How long after a tool changed text a change of the person's there is recorded.")

(defvar superchat-tools--changes nil
  "While a synchronous tool runs, a cons whose car lists (BUFFER BEG END),
the regions it changed, BEG and END markers.")

(defvar-local superchat-tools--watches nil
  "Regions tools changed in this buffer: (BEG END CELL), CELL shared by the
regions of one tool entry, (TAPE ID AT DONE).")

(defvar superchat-tools--hits nil
  "Watches the current command touched: (WATCH BUFFER UNDO).")

(defun superchat-tools--changed (beg end _length)
  "Note that the running tool changed BEG to END of the current buffer."
  (when (and superchat-tools--running (not (string-prefix-p " " (buffer-name))))
    (let ((head (car (car superchat-tools--changes))))
      ;; Successive changes of one place make one region, not a marker each.
      (if (and head (eq (car head) (current-buffer))
               (<= beg (nth 2 head)) (>= end (nth 1 head)))
          (progn (when (< beg (nth 1 head)) (set-marker (nth 1 head) beg))
                 (when (> end (nth 2 head)) (set-marker (nth 2 head) end)))
        ;; Text the person types at either edge stays outside the region.
        (push (list (current-buffer) (copy-marker beg t) (copy-marker end))
              (car superchat-tools--changes))))))

(defun superchat-tools--watch (tape id changes)
  "Watch CHANGES, the regions the call of tool entry ID of TAPE changed."
  (let ((cell (list tape id (float-time) nil)))
    (dolist (c changes)
      ;; A read-only buffer is made by its mode (an agenda, a log), not
      ;; edited: refreshing it is not rework.
      (when (and (buffer-live-p (car c)) (not (buffer-local-value 'buffer-read-only (car c))))
        (with-current-buffer (car c)
          (push (list (nth 1 c) (nth 2 c) cell) superchat-tools--watches)
          (add-hook 'before-change-functions #'superchat-tools--touched nil t))))
    (when changes
      (add-hook 'pre-command-hook #'superchat-tools--forget)
      (add-hook 'post-command-hook #'superchat-tools--record))))

(defun superchat-tools--overlaps (beg end wbeg wend)
  "Whether a change of BEG to END touches the region WBEG to WEND.
Typing just before or after the region continues it, so does not count."
  (cond ((= wbeg wend) (and (<= beg wend) (<= wbeg end)))
        ((= beg end) (and (< wbeg beg) (< beg wend)))
        (t (and (< beg wend) (< wbeg end)))))

(defun superchat-tools--touched (beg end)
  "Note the watches a command of the person's touches with BEG to END."
  (when (and this-command (not superchat-tools--running)
             ;; Emacs 30 has only this name; later Emacs keeps it as an alias.
             (not (with-suppressed-warnings ((obsolete revert-buffer-in-progress-p))
                    revert-buffer-in-progress-p)))
    (let ((now (float-time)))
      (setq superchat-tools--watches
            (cl-remove-if (lambda (w) (or (nth 3 (nth 2 w))
                                          (> (- now (nth 2 (nth 2 w))) superchat-tools--rework-seconds)))
                          superchat-tools--watches))
      (dolist (w superchat-tools--watches)
        (when (and (not (assq w superchat-tools--hits))
                   (superchat-tools--overlaps beg end (marker-position (nth 0 w)) (marker-position (nth 1 w))))
          (push (list w (current-buffer)
                      (and (symbolp this-command) (string-match-p "undo" (symbol-name this-command))))
                superchat-tools--hits))))))

(defun superchat-tools--forget ()
  "Changes made between commands, by timers and processes, are not the person's."
  (setq superchat-tools--hits nil))

(defun superchat-tools--record ()
  "Append a `rework' event for each tool entry the command just touched, once."
  (let ((hits (reverse superchat-tools--hits)))
    (setq superchat-tools--hits nil)
    (dolist (h hits)
      (let* ((cell (nth 2 (car h))) (buffer (nth 1 h)))
        (unless (nth 3 cell)
          (setcar (nthcdr 3 cell) t)
          (let ((file (buffer-file-name buffer))
                (seconds (round (- (float-time) (nth 2 cell)))))
            ;; Appending must not break the person's command; what fails is shown.
            (condition-case err
                (superchat-tape-append
                 (nth 0 cell) 'event
                 (format "The person %s what #%d changed in %s, %ds later"
                         (if (nth 2 h) "undid" "changed") (nth 1 cell) (buffer-name buffer) seconds)
                 :data (list :type "rework" :buffer (buffer-name buffer) :path file
                             :seconds seconds :undo (and (nth 2 h) t))
                 :refs (list (nth 1 cell)))
              (error (message "Superchat: a change of yours was not recorded: %s"
                              (error-message-string err))))))))))

(defun superchat-tool-call (tape call on-result &optional cancelled offered)
  "Run CALL, (:id S :name S :args PLIST), for timeline TAPE.
OFFERED, when non-nil, the names the request offered: a call of another tool
is an error result, which says to load it when it is deferred.
CANCELLED, a function of no arguments, is asked once the user has answered:
when it says yes the tool does not run and its result is `Cancelled.'.
Append the result as a tool entry and call ON-RESULT with it once: before this
returns for a synchronous tool, later for an asynchronous one.  When the
question about it must wait (the ask function said `later'), nothing runs and
ON-RESULT gets the `question' event instead.  Return nil, or
a function that stops the tool: then nothing is appended and ON-RESULT is
not called.  Whatever the tool or the user does, the result is an entry."
  (let ((starting t) (changes (list nil)) finished pending stop)
    (cl-labels ((deliver (text errorp)
                  (funcall on-result
                           ;; A quit must not leave a call without its result.
                           (let ((inhibit-quit t)
                                 (summary (superchat-tools--summary (plist-get call :args))))
                             (if (eq text 'later)
                                 (superchat-tape-append
                                  tape 'event (format "%s %s" (plist-get call :name) summary)
                                  :data (list :type "question" :call-id (plist-get call :id)
                                              :tool (plist-get call :name) :summary summary))
                               (let ((entry (superchat-tape-append
                                             tape 'tool (superchat-tools--cut text)
                                             :data (list :call-id (plist-get call :id)
                                                         :name (plist-get call :name)
                                                         :error (and errorp t)))))
                                 (superchat-tools--watch tape (plist-get entry :id) (car changes))
                                 entry)))))
                (finish (text errorp)
                  (unless finished
                    (setq finished t)
                    ;; Delivered after FUNCTION returned, so that what ON-RESULT
                    ;; signals is not taken for the tool's error.
                    (if starting (setq pending (cons text errorp)) (deliver text errorp))))
                (fail (text)
                  (setq finished t pending (cons text t))))
      (let ((name (plist-get call :name)))
        ;; An unknown tool is answered as unknown, below.
        (if (and offered (gethash name superchat-tools--registry) (not (member name offered)))
            (fail (if (plist-get (gethash name superchat-tools--registry) :deferred)
                      (format "Error: %s is not loaded: call load_tools with its name first" name)
                    (format "Error: %s is not offered in this conversation" name)))
          (condition-case err (setq stop (let ((inhibit-quit nil)
                                               (outer (not superchat-tools--changes))
                                               (superchat-tools--changes changes))
                                           (when outer (add-hook 'after-change-functions #'superchat-tools--changed))
                                           (unwind-protect
                                               (superchat-tools--start tape call #'finish cancelled)
                                             (when outer
                                               (remove-hook 'after-change-functions #'superchat-tools--changed)))))
            (error (fail (format "Error: %s" (error-message-string err))))
            (quit (fail "Interrupted by the user.")))))
      (setq starting nil)
      (if pending
          (progn (deliver (car pending) (cdr pending)) nil)
        (lambda ()
          (unless finished
            (setq finished t)
            (when stop (funcall stop))))))))

(superchat-tool-define
 "load_tools" :class 'read
 :description "Load deferred tools by name, from the list in the system prompt, or a skill's interface by the skill's name; they are offered from your next request on, in this conversation for good."
 :args '((:name "names" :type string :description "Tool names, separated by commas or spaces" :required t))
 :function (lambda (args)
             (let* ((names (cl-loop for n in (split-string (plist-get args :names) "[, \t\n]+" t)
                                    ;; A skill's name loads its interface.
                                    append (or (superchat-tool-skill-tools n) (list n))))
                    (bad (cl-remove-if (lambda (n) (plist-get (gethash n superchat-tools--registry) :deferred))
                                       names)))
               (when bad (error "Not deferred tools: %s" (string-join bad ", ")))
               (superchat-tape-append superchat-tool-tape 'event (concat "Loaded " (string-join names ", "))
                                      :data (list :type "load" :tools names))
               (format "Loaded %s; offered from your next request." (string-join names ", ")))))

;;; Reading

(defconst superchat-tools--path-note
  "PATH is relative to the project, or absolute (~ works). A file outside the project is read only after the user agrees."
  "What a reading tool says of its path: the model must not think it is bound
to the project and turn to `shell', which the user cannot judge as well.")

(defconst superchat-tools--division
  "Files go through read, grep, find, edit and write; edit and write save the file. Outside programs go through shell, the running Emacs through eval_elisp."
  "What each tool that touches files says of the division of the tools.")

(defun superchat-tools--describe (&rest parts)
  "A file tool's description: PARTS, then the division of the tools."
  (string-join (append parts (list superchat-tools--division)) " "))

(defun superchat-tools--path (path)
  "Absolute name of PATH, relative to `default-directory'; a relative PATH is
an error in a timeline with no working directory."
  (when (and superchat-tools--loose (not (file-name-absolute-p path)))
    (error "This conversation has no working directory: give an absolute path"))
  (expand-file-name path default-directory))

(defun superchat-tools-scratch (tape)
  "The directory, made when missing, where a call of timeline TAPE runs when
it has no working directory: a process it starts needs one that exists."
  (let ((dir (expand-file-name (concat "superchat-" (replace-regexp-in-string "[^A-Za-z0-9_-]" "_" tape) "/")
                               temporary-file-directory)))
    (make-directory dir t)
    dir))

(defun superchat-tools--buffer (name)
  "The live buffer called NAME, or an error."
  (or (get-buffer name) (error "No buffer named %s" name)))

(defun superchat-tools--number (value default)
  "VALUE as a number, DEFAULT when it is nil.
A model may send a number as a string."
  (cond ((null value) default)
        ((stringp value) (string-to-number value))
        (t value)))

(defun superchat-tools--count (value default)
  "VALUE as a whole number of at least 1, DEFAULT when it is nil.
JSON has one number type: a count may come as 2.0."
  (max 1 (truncate (superchat-tools--number value default))))

(defun superchat-tools--room ()
  "The characters a tool's own text may take.  The rest of
`superchat-tool-max-chars' is for its notices, so that the cut of the whole
result never takes one."
  (max 1 (- superchat-tool-max-chars (min 1000 (/ superchat-tool-max-chars 4)))))

(defun superchat-tools--noted (text notices)
  "TEXT, then NOTICES that are not nil, in brackets, after a blank line."
  (let ((notes (mapconcat (lambda (n) (concat "[" n "]")) (delq nil notices) "\n")))
    (cond ((string-empty-p notes) text)
          ((string-empty-p text) notes)
          (t (concat text "\n\n" notes)))))

(defun superchat-tools--join (lines)
  "As many whole LINES as fit the room, joined by newlines, with the notice
that some were left out, or nil: (TEXT . NOTICE)."
  (let ((room (superchat-tools--room)) (size -1) kept)
    (while (and lines (<= (+ size 1 (length (car lines))) room))
      (cl-incf size (1+ (length (car lines))))
      (push (pop lines) kept))
    (cons (string-join (nreverse kept) "\n")
          (and lines (format "%d characters limit reached" room)))))

(defun superchat-tools--lines (args what)
  "The lines of the current buffer from ARGS' :offset, whole, at most its
:limit, 2000 and the room, with the notice that names the next offset.
WHAT, \"file\" or \"buffer\", is what the notices call the text."
  (save-excursion
    (save-restriction
      (widen)
      (let* ((total (count-lines (point-min) (point-max)))
             (from (superchat-tools--count (plist-get args :offset) 1))
             (limit (and (plist-get args :limit) (superchat-tools--count (plist-get args :limit) 1)))
             (most (min 2000 (or limit 2000)))
             (room (superchat-tools--room))
             (to (1- from))
             start end cut)
        (when (> from (max total 1))
          (error "Offset %d is beyond end of %s (%d lines total)" from what total))
        (goto-char (point-min))
        (forward-line (1- from))
        (setq start (point) end (point))
        (while (and (not cut) (< (- to from -1) most) (< to total))
          (if (> (- (pos-eol) start) room)
              (setq cut t)
            (setq to (1+ to) end (pos-eol))
            (forward-line 1)))
        (if (and cut (< to from))
            (let ((next (if (< from total) (format " Use offset=%d to continue." (1+ from)) "")))
              (superchat-tools--noted
               (buffer-substring-no-properties start (+ start room))
               (list (format "Line %d is %d characters; showing the first %d.%s"
                             from (- (pos-eol) start) room next))))
          (let ((next (format "Use offset=%d to continue." (1+ to))))
            (superchat-tools--noted
             (buffer-substring-no-properties start end)
             (list (cond ((= to total) nil)
                         (cut (format "Showing lines %d-%d of %d (%d characters limit). %s"
                                      from to total room next))
                         ((and limit (<= limit 2000))
                          (format "%d more lines in %s. %s" (- total to) what next))
                         (t (format "Showing lines %d-%d of %d. %s" from to total next)))))))))))

(defconst superchat-tools--read-args
  '((:name "offset" :type number :description "First line, 1-indexed, default 1")
    (:name "limit" :type number :description "Most lines to read"))
  "The arguments that choose which lines a read returns.")

(defun superchat-tools--listing (dir args)
  "The entries of directory DIR, sorted ignoring case, a / after a directory,
at most ARGS' :limit (default 500)."
  (let* ((limit (superchat-tools--count (plist-get args :limit) 500))
         (names (sort (directory-files dir nil directory-files-no-dot-files-regexp t)
                      (lambda (a b) (string< (downcase a) (downcase b)))))
         (joined (superchat-tools--join
                  (mapcar (lambda (n) (if (file-directory-p (expand-file-name n dir)) (concat n "/") n))
                          (take limit names)))))
    (superchat-tools--noted
     (if names (car joined) "(empty directory)")
     (list (and (> (length names) limit)
                (format "%d entries limit reached. Use limit=%d for more" limit (* 2 limit)))
           (cdr joined)))))

(superchat-tool-define
 "read" :class 'read
 :description (superchat-tools--describe
               "Read a file or an Emacs buffer as text, without line numbers, at most 2000 lines or the"
               "character limit a call; a notice at the end names the offset to continue from."
               "Unsaved edits in a file's buffer are seen. A directory is listed: its entries, a / after"
               "directories, dotfiles included, LIMIT entries at most. To learn a file's line count,"
               "read it with limit 1." superchat-tools--path-note)
 :args (append '((:name "path" :type string :description "File or directory to read; or give buffer")
                 (:name "buffer" :type string :description "Buffer to read; or give path"))
               superchat-tools--read-args)
 :function (lambda (args)
             (let ((path (plist-get args :path)) (name (plist-get args :buffer)))
               (superchat-tools--either path name)
               (if name
                   (with-current-buffer (superchat-tools--buffer name)
                     (superchat-tools--lines args "buffer"))
                 (let ((file (superchat-tools--path path)))
                   (cond ((file-directory-p file) (superchat-tools--listing file args))
                         ((find-buffer-visiting file)
                          (with-current-buffer (find-buffer-visiting file)
                            (superchat-tools--lines args "file")))
                         (t (with-temp-buffer (insert-file-contents file)
                                              (superchat-tools--lines args "file")))))))))

;;; Searching

(defconst superchat-tools--late
  "Stopped after 10 seconds. Give a narrower path or glob"
  "The notice of a listing or search that ran out of time.")

(defun superchat-tools--spawn (command seconds finish &optional enough spill)
  "Run COMMAND, a list, with no input.  Call FINISH once with the output and
why it ended: the exit status, `timeout' after SECONDS, `cut' when the output
passed four times `superchat-tool-max-chars', or `enough' when ENOUGH, called
in the process buffer, says so.  With SPILL, a function called in the process
buffer once it holds more than that, the process goes on: SPILL makes room,
and returns non-nil when the output is too large to go on (`cut').
Return a function that kills the process and cancels the timer; FINISH is then
not called.  The buffer is killed always."
  (let* ((buffer (generate-new-buffer " *superchat-process*" t))
         (limit (* 4 superchat-tool-max-chars))
         (ended nil) timer process)
    (cl-flet ((end (why)
                (unless ended
                  (setq ended t)
                  (cancel-timer timer)
                  (delete-process process)
                  (let ((output (with-current-buffer buffer (buffer-string))))
                    (kill-buffer buffer)
                    ;; WHY nil: the caller stopped it and wants no result.
                    (when why (funcall finish output why))))))
      (condition-case err
          (setq process
                (make-process
                 :name "superchat-process" :buffer buffer :command command
                 :connection-type 'pipe :noquery t :file-handler t
                 :filter (lambda (process text)
                           (when (buffer-live-p (process-buffer process))
                             (with-current-buffer (process-buffer process)
                               (goto-char (point-max))
                               (insert text)
                               (cond ((<= (buffer-size) limit)
                                      (when (and enough (funcall enough)) (end 'enough)))
                                     (spill (when (funcall spill) (end 'cut)))
                                     (t (delete-region (1+ limit) (point-max))
                                        (end 'cut))))))
                 :sentinel (lambda (process _)
                             (unless (process-live-p process)
                               (end (process-exit-status process))))))
        (error (kill-buffer buffer) (signal (car err) (cdr err))))
      (setq timer (run-at-time seconds nil (lambda () (end 'timeout))))
      ;; A fast command may have exited already; it needs no end of input.
      (when (process-live-p process) (process-send-eof process))
      (lambda () (end nil)))))

(defun superchat-tools--glob (glob)
  "A regexp for GLOB: * and ? stay within a directory, ** crosses them,
{a,b} is either, [...] is a class."
  (let ((pos 0) (depth 0) parts)
    (while (string-match "\\*\\*/\\|\\*\\*\\|[*?{},]\\|\\[!?]?[^]]*]" glob pos)
      (push (regexp-quote (substring glob pos (match-beginning 0))) parts)
      (let ((token (match-string 0 glob)))
        (push (pcase token
                ("**/" "\\(?:.*/\\)?") ("**" ".*") ("*" "[^/]*") ("?" "[^/]")
                ("{" (cl-incf depth) "\\(?:")
                ("}" (if (> depth 0) (progn (cl-decf depth) "\\)") "}"))
                ("," (if (> depth 0) "\\|" ","))
                (_ (if (string-prefix-p "[!" token) (concat "[^" (substring token 2)) token)))
              parts))
      (setq pos (match-end 0)))
    (concat "\\`" (apply #'concat (nreverse parts)) (regexp-quote (substring glob pos)) "\\'")))

(defun superchat-tools--files (dir glob deadline finish &optional listing)
  "List files under DIR matching GLOB asynchronously, stopping at DEADLINE.
Calls FINISH once with (FILES LATE), FILES sorted and relative to DIR.
Uses `git ls-files' when DIR is in a Git project (so .gitignore counts),
else `find' (pruning .git).  Without LISTING (`grep'), directories and
symlinks are left out.  Returns a function that stops the process."
  (let* ((dir (file-name-as-directory dir))
         (git (and (file-in-directory-p dir default-directory)
                   (when-let* ((project (project-current nil default-directory)))
                     (and (eq (car-safe project) 'vc) (eq (cadr project) 'Git)))))
         (command (cond (git '("git" "ls-files" "-z" "--cached" "--others" "--exclude-standard"))
                        (listing '("find" "." "-name" ".git" "-prune" "-o" "-print0"))
                        (t '("find" "." "-name" ".git" "-prune" "-o" "!" "-type" "d" "!" "-type" "l" "-print0"))))
         (regexp (and glob (superchat-tools--glob glob)))
         (by-path (and glob (string-search "/" glob)))
         (carry "") (matches nil) (ended nil) timer process errproc)
    (cl-labels
        ((keep (raw)
           (let ((name (if (string-prefix-p "./" raw) (substring raw 2) raw)))
             (when (and (not (string-empty-p name)) (not (equal name "."))
                        (or (not regexp)
                            (string-match-p regexp (if by-path name (file-name-nondirectory name))))
                        (or listing (not git) (not (file-symlink-p (expand-file-name name dir)))))
               (push name matches))))
         (end (why)
           (unless ended
             (setq ended t)
             (when timer (cancel-timer timer))
             (when (process-live-p process) (delete-process process))
             (when (process-live-p errproc) (delete-process errproc))
             (unless (eq why 'stop)
               (unless (string-empty-p carry) (keep carry))
               (funcall finish (sort matches #'string<) (eq why 'timeout))))))
      (let ((default-directory dir))
        (setq errproc (make-pipe-process :name "superchat-stderr" :buffer nil
                                         :noquery t :sentinel #'ignore :filter #'ignore))
        (condition-case err
            (setq process
                  (make-process
                   :name "superchat-process" :buffer nil :command command
                   :connection-type 'pipe :noquery t :file-handler t :stderr errproc
                   :filter (lambda (_ text)
                             (unless ended
                               (let* ((parts (split-string (concat carry text) "\0"))
                                      (tail (last parts)))
                                 (setq carry (car tail))
                                 (while (cdr parts) (keep (pop parts))))))
                   :sentinel (lambda (proc _) (unless (process-live-p proc) (end nil)))))
          (error (delete-process errproc) (signal (car err) (cdr err)))))
      (setq timer (run-at-time (max 0.1 (- deadline (float-time))) nil (lambda () (end 'timeout))))
      (when (process-live-p process) (process-send-eof process))
      (lambda () (end 'stop)))))


(defun superchat-tools--matches (text)
  "How many match lines of grep --null are in TEXT."
  (let ((n 0) (pos 0))
    (while (string-match "\0[0-9]+:" text pos)
      (setq n (1+ n) pos (match-end 0)))
    n))

(defun superchat-tools--grep (switches files limit deadline finish)
  "Run grep with SWITCHES on FILES, a batch at a time so that no command line
is too long, until more than LIMIT matches, DEADLINE or four times
`superchat-tool-max-chars' of output.  Call FINISH once with the output and why
it ended, as `superchat-tools--spawn' says, or with a message for an error
after the first batch.  Return a function that stops it."
  (let ((dir default-directory) (output "") (found 0) (status 1) stop)
    (cl-labels
        ((run (files)
           (let ((default-directory dir) (batch nil) (size 0) (batch-found 0) (scanned 1))
             (while (and files (or (null batch) (< (+ size (length (car files))) 100000)))
               (cl-incf size (1+ (length (car files))))
               (push (pop files) batch))
             (setq stop (superchat-tools--spawn
                         (append '("grep") switches '("--") (nreverse batch))
                         (max 1 (- deadline (float-time)))
                         (lambda (text why)
                           (setq output (concat output text)
                                 found (superchat-tools--matches output)
                                 status (if (or (eql why 0) (eql status 0)) 0 why))
                           (if (and files (integerp why) (<= found limit)
                                    (< (length output) (* 4 superchat-tool-max-chars)))
                               (condition-case err (run files)
                                 (error (funcall finish output (error-message-string err))))
                             (funcall finish output (if (integerp why) status why))))
                         (lambda ()
                           (save-excursion
                             (let ((end (progn (goto-char (point-max)) (line-beginning-position))))
                               (goto-char scanned)
                               (while (re-search-forward "\0[0-9]+:" end t) (cl-incf batch-found))
                               (setq scanned end)))
                           (> (+ found batch-found) limit)))))))
      (run files)
      (lambda () (funcall stop)))))

(defun superchat-tools--grep-result (output why limit deadline)
  "The result of `grep' from grep's OUTPUT and WHY it ended, LIMIT matches."
  (let ((found 0) more long lines)
    (dolist (line (split-string output "\n" t))
      (when (and (not more)
                 (string-match "\\`\\([^\0]*\\)\0\\([0-9]+\\)\\([:-]\\)\\(.*\\)" line))
        (let ((sep (match-string 3 line)) (text (match-string 4 line)))
          (if (and (equal sep ":") (= found limit))
              (setq more t)
            (when (equal sep ":") (cl-incf found))
            (when (> (length text) 500) (setq long t text (concat (substring text 0 500) "...")))
            (push (format "%s%s%s%s %s" (match-string 1 line) sep (match-string 2 line) sep text)
                  lines)))))
    (if (and (null lines) (integerp why) (> why 1))
        (error "grep exited with status %s" why)
      (let ((joined (superchat-tools--join (nreverse lines))))
        (superchat-tools--noted
         (if lines (car joined) "No matches found")
         (list (and more (format "%d matches limit reached. Use limit=%d for more, or refine pattern"
                                 limit (* 2 limit)))
               (or (cdr joined)
                   (and (eq why 'cut) (format "%d characters limit reached" (superchat-tools--room))))
               (and long "Some lines truncated to 500 chars. Use read to see full lines")
               (and (>= (float-time) deadline) superchat-tools--late)))))))

(superchat-tool-define
 "grep" :class 'read :async t
 :description (superchat-tools--describe
               "Search the contents of files for a POSIX extended regular expression (grep -E):"
               "no inline flags such as (?i); ignore case with ignore_case."
               "To see the lines around a match, give context rather than reading the file again."
               "Lines come as PATH:LINE: TEXT, context lines as PATH-LINE- TEXT."
               "The project's files respect .gitignore. Notices at the end say what was left out."
               superchat-tools--path-note)
 :args '((:name "pattern" :type string :description "Regular expression, or a fixed string with literal" :required t)
         (:name "path" :type string :description "File or directory to search, default the project")
         (:name "glob" :type string :description "Only files matching this glob, e.g. *.el or src/**/*.ts")
         (:name "ignore_case" :type boolean :description "Ignore case")
         (:name "literal" :type boolean :description "PATTERN is a fixed string")
         (:name "context" :type number :description "Lines before and after each match")
         (:name "limit" :type number :description "Most matches, default 100"))
 :function (lambda (args done)
             (let* ((path (superchat-tools--path (or (plist-get args :path) ".")))
                    (deadline (+ (float-time) 10))
                    (limit (superchat-tools--count (plist-get args :limit) 100))
                    (context (truncate (superchat-tools--number (plist-get args :context) 0)))
                    (is-dir (file-directory-p path))
                    (_ (unless (or is-dir (file-exists-p path))
                         (error "No such file or directory: %s" (plist-get args :path))))
                    ;; The path the permission was decided for: grep runs in it.
                    (search-dir (file-name-as-directory
                                 (if is-dir path (file-name-directory path))))
                    (switches (append (list "-nHIs" "--null" (if (plist-get args :literal) "-F" "-E"))
                                      (and (plist-get args :ignore_case) '("-i"))
                                      (and (> context 0) (list (format "-C%d" context)))
                                      (list "-e" (plist-get args :pattern))))
                    (stopped nil) (stop nil))
               (cl-flet ((run (files late)
                           (unless stopped
                             (let ((default-directory search-dir)
                                   (end (if late 0 deadline)))
                               (if (null files)
                                   (funcall done (superchat-tools--grep-result "" 1 limit end))
                                 (setq stop
                                       (superchat-tools--grep
                                        switches files limit deadline
                                        (lambda (output why)
                                          ;; This runs in grep's sentinel: a signal here reaches no one.
                                          (let ((result (and (not (stringp why))
                                                             (condition-case err
                                                                 (superchat-tools--grep-result output why limit end)
                                                               (error (setq why (error-message-string err)) nil)))))
                                            (if (stringp why) (funcall done nil why) (funcall done result)))))))))))
                 (if is-dir
                     (setq stop (superchat-tools--files path (plist-get args :glob) deadline #'run))
                   (run (list (file-name-nondirectory path)) nil))
                 (lambda () (setq stopped t) (when stop (funcall stop)))))))

(superchat-tool-define
 "find" :class 'read :async t
 :description (superchat-tools--describe
               "Find files whose path matches a glob: without / it matches names at any depth"
               "(*.el), with / the path relative to PATH (src/**/*.ts). Paths come relative to PATH."
               "To find a file by name, give a name pattern such as *diary*: never walk directories by reading them."
               superchat-tools--path-note)
 :args '((:name "pattern" :type string :description "Glob" :required t)
         (:name "path" :type string :description "Directory to search, default the project")
         (:name "limit" :type number :description "Most results, default 1000"))
 :function (lambda (args done)
             (let* ((path (superchat-tools--path (or (plist-get args :path) ".")))
                    (deadline (+ (float-time) 10))
                    (limit (superchat-tools--count (plist-get args :limit) 1000)))
               (unless (file-directory-p path)
                 (error "Not a directory: %s" (plist-get args :path)))
               (superchat-tools--files
                path (plist-get args :pattern) deadline
                (lambda (files late)
                  (let* ((shown (mapcar (lambda (name)
                                          (if (file-directory-p (expand-file-name name path))
                                              (concat name "/") name))
                                        (take limit files)))
                         (joined (superchat-tools--join shown)))
                    (funcall done
                             (superchat-tools--noted
                              (if files (car joined) "No files found matching pattern")
                              (list (and (> (length files) limit)
                                         (format "%d results limit reached. Use limit=%d for more, or refine pattern"
                                                 limit (* 2 limit)))
                                    (cdr joined)
                                    (and (or late (>= (float-time) deadline))
                                         superchat-tools--late))))))
                t))))

;;; Changing

(defun superchat-tools--either (path buffer)
  "An error unless exactly one of PATH and BUFFER is given."
  (unless (xor path buffer) (error "Give exactly one of path and buffer")))

(defun superchat-tools--visit (file function)
  "Call FUNCTION in the buffer visiting FILE, visiting it when none does.
A buffer visited here is killed again when FUNCTION signals: nothing in it
is worth keeping."
  (when (file-directory-p file) (error "%s is a directory" file))
  (let* ((old (find-buffer-visiting file))
         ;; Only local variables already trusted: a question here would
         ;; hold Emacs, and nobody may be watching.
         (buffer (or old (let ((enable-local-variables :safe)) (find-file-noselect file))))
         done)
    (unwind-protect
        (prog1 (with-current-buffer buffer (funcall function)) (setq done t))
      (unless (or done old) (kill-buffer buffer)))))

(defun superchat-tools--replace (old new)
  "Replace the one occurrence of OLD in the current buffer by NEW, one undo step.
Case and overlapping occurrences count."
  (when (string-empty-p old) (error "OLD is empty"))
  (let ((case-fold-search nil) (n 0))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (search-forward old nil t)
          (cl-incf n)
          (goto-char (1+ (match-beginning 0))))
        (unless (= n 1)
          (error "OLD occurs %d times in %s; it must occur exactly once" n (buffer-name)))
        (goto-char (point-min))
        (search-forward old)
        (undo-boundary)
        (replace-match new t t)
        (undo-boundary)))))

(defun superchat-tools--save (unsaved on-done)
  "Save the current buffer to its file, unless it visits none or UNSAVED, the
person's own changes it held before the tool changed it, which are theirs to
save.  Call ON-DONE with the notices of the save and its lint; return a
function that stops an asynchronous lint, or nil."
  (cond
   ((not buffer-file-name) (funcall on-done nil) nil)
   (unsaved (funcall on-done (list "Not saved: the buffer held unsaved changes of the person's; they save it")) nil)
   (t (let ((before (buffer-substring-no-properties (point-min) (point-max))))
        (make-directory (file-name-directory buffer-file-name) t)
        (unless (file-exists-p buffer-file-name) (set-buffer-modified-p t))
        ;; Quiet: a save message in the echo area for each change is noise.
        (let ((require-final-newline nil) (make-backup-files nil) (save-silently t))
          (save-buffer))
        (let ((changed (unless (string= before (buffer-substring-no-properties (point-min) (point-max)))
                         "Saving changed the text (a hook of the person's, such as a formatter); read it before the next edit")))
          (superchat-lint-check buffer-file-name
                                (lambda (lint) (funcall on-done (cons changed lint)))))))))

(defun superchat-tools--change (path name function on-done)
  "Call FUNCTION in buffer NAME, or in the buffer visiting PATH (visited when
none does), then save and lint it; call ON-DONE with the notices."
  (cl-flet ((change () (let ((unsaved (and buffer-file-name (buffer-modified-p))))
                         (funcall function)
                         (superchat-tools--save unsaved on-done))))
    (if name
        (with-current-buffer (superchat-tools--buffer name) (change))
      (superchat-tools--visit (superchat-tools--path path) #'change))))

(superchat-tool-define
 "edit" :class 'write :async t
 :description (superchat-tools--describe
               "Replace OLD by NEW in a file, or in an Emacs buffer, and save it."
               "OLD must occur exactly once. The person can undo it in the file's buffer.")
 :args '((:name "path" :type string :description "File to edit; or give buffer")
         (:name "buffer" :type string :description "Buffer to edit; or give path")
         (:name "old" :type string :description "Text to replace, exactly once" :required t)
         (:name "new" :type string :description "Replacement" :required t))
 :function (lambda (args done)
             (let ((path (plist-get args :path)) (name (plist-get args :buffer)))
               (superchat-tools--either path name)
               (when (and path (not (find-buffer-visiting (superchat-tools--path path)))
                          (not (file-exists-p (superchat-tools--path path))))
                 (error "No such file: %s" path))
               (superchat-tools--change
                path name (lambda () (superchat-tools--replace (plist-get args :old)
                                                               (plist-get args :new)))
                (lambda (notices)
                  (funcall done (superchat-tools--noted
                                 (format "Replaced 1 block in %s." (or name path)) notices)))))))

(superchat-tool-define
 "write" :class 'write :async t
 :description (superchat-tools--describe
               "Make CONTENT the whole text of a file, created with its directory if it does"
               "not exist, and save it.")
 :args '((:name "path" :type string :description "File to write" :required t)
         (:name "content" :type string :description "The whole new content" :required t))
 :function (lambda (args done)
             (let ((content (plist-get args :content)) (path (plist-get args :path)))
               (superchat-tools--change
                path nil
                (lambda ()
                  ;; A new file in a new directory is visited read-only.
                  (unless (file-exists-p buffer-file-name) (setq buffer-read-only nil))
                  (save-restriction
                    (widen)
                    (undo-boundary)
                    (erase-buffer)
                    (insert content)
                    (undo-boundary)))
                (lambda (notices)
                  (funcall done (superchat-tools--noted
                                 (format "Wrote %d characters to %s." (length content) path) notices)))))))

;;; Executing

(defvar superchat-eval-seconds 30
  "Seconds `eval_elisp' runs before a process outside Emacs stops it.")

(superchat-tool-define
 "eval_elisp" :class 'exec
 :description "Evaluate Emacs Lisp forms in order (lexical binding) in the running Emacs. Returns what was messaged, then the value of each form, one line each. Emacs waits while they run: code still running after superchat-eval-seconds is stopped, so every loop must end. Files go through read, edit and the other file tools; outside programs through shell."
 :args '((:name "code" :type string :description "One or more forms" :required t))
 :function (lambda (args)
             (let ((forms nil) (values nil) (stopped (list nil))
                   (log (get-buffer-create "*Messages*")))
               (with-temp-buffer
                 (insert (plist-get args :code))
                 (goto-char (point-min))
                 (with-syntax-table emacs-lisp-mode-syntax-table
                   (while (progn (forward-comment (buffer-size)) (not (eobp)))
                     (push (condition-case err (read (current-buffer))
                             (error (error "Cannot read the code after character %d: %s"
                                           (point) (error-message-string err))))
                           forms))))
               (let ((from (with-current-buffer log (copy-marker (point-max))))
                     ;; No timer runs while Lisp runs, so a process sends the
                     ;; signal that `debug-on-event' turns into a quit, which
                     ;; `inhibit-quit' cannot hold.  It sends it again each
                     ;; second until deleted, in case one is lost.
                     (watchdog (let ((default-directory temporary-file-directory))
                                 (make-process
                                  :name "superchat-watchdog" :noquery t :connection-type 'pipe
                                  :command (list "sh" "-c" (format "sleep %s; while kill -s USR1 %d; do sleep 1; done"
                                                                   superchat-eval-seconds (emacs-pid)))))))
                 (unwind-protect
                     ;; The debugger would hold the run, and Emacs with it, until
                     ;; the person leaves it: an error is the result instead.
                     ;; Only the signal sets `debug-on-quit', and it asks for the
                     ;; debugger too.  `signal-hook-function' sees the quit before
                     ;; any handler of the code could catch it; the person's C-g
                     ;; goes on to `superchat-tool-call'.
                     (when (catch stopped
                             (let* ((stop (lambda (&rest _) (when debug-on-quit (throw stopped t))))
                                    (debug-on-error nil) (debug-on-signal nil) (debug-on-quit nil)
                                    (debug-on-next-call nil) (debug-on-event 'sigusr1)
                                    (debugger stop) (signal-hook-function stop))
                               (dolist (form (nreverse forms)) (push (eval form t) values))))
                       (error "Stopped after %s seconds: Emacs waits while the code runs"
                              superchat-eval-seconds))
                   (delete-process watchdog))
                 (concat (with-current-buffer log (buffer-substring-no-properties from (point-max)))
                         (let ((print-escape-newlines t) (print-circle t))
                           (mapconcat (lambda (v) (prin1-to-string (superchat-tool-plain v)))
                                      (nreverse values) "\n")))))))

(defun superchat-tool-plain (value &optional depth seen)
  "VALUE with the text properties of its strings left out, keeping shared
structure and cycles, so that `print-circle' prints it.  Past DEPTH 50 of
nesting VALUE is kept as it is.  SEEN maps what was copied to its copy."
  (let ((depth (or depth 0)))
    (cond ((stringp value) (substring-no-properties value))
          ((not (or (consp value) (and (vectorp value) (not (recordp value))))) value)
          ((and seen (gethash value seen)))
          ((> depth 50) value)
          (t (let ((seen (or seen (make-hash-table :test #'eq))))
               (if (consp value)
                   (let* ((head (cons nil nil)) (tail head) (cur value))
                     (puthash cur head seen)
                     (while (progn
                              (setcar tail (superchat-tool-plain (car cur) (1+ depth) seen))
                              (setq cur (cdr cur))
                              (when (and (consp cur) (not (gethash cur seen)))
                                (puthash cur (setq tail (setcdr tail (cons nil nil))) seen))))
                     (setcdr tail (superchat-tool-plain cur depth seen))
                     head)
                 (let ((out (make-vector (length value) nil)))
                   (puthash value out seen)
                   (dotimes (i (length value))
                     (aset out i (superchat-tool-plain (aref value i) (1+ depth) seen)))
                   out)))))))

(defun superchat-tools--tail (output file spilled)
  "The end of a command's OUTPUT that fits, whole lines, with the notice of
the cut.  FILE holds what came before OUTPUT, SPILLED newlines, or is nil.
When something is cut the whole output is in FILE, made here if needed."
  (let* ((text (string-remove-suffix "\n" output))
         (rest (and (not (string-empty-p text)) (nreverse (split-string text "\n"))))
         (total (+ spilled (length rest)))
         (room (superchat-tools--room))
         (size -1) (n 0) kept)
    (while (and rest (< n 2000) (<= (+ size 1 (length (car rest))) room))
      (cl-incf size (1+ (length (car rest))))
      (cl-incf n)
      (push (pop rest) kept))
    ;; A single line longer than the room: its end, where an error would be.
    (when (and rest (null kept))
      (push (substring (pop rest) (- room)) kept)
      (setq n 1))
    (when (or rest file)
      (let ((coding-system-for-write 'utf-8))
        (write-region output nil (or file (setq file (make-temp-file "superchat-shell-")))
                      t 'silent)))
    (cons (string-join kept "\n")
          (and file (format "Showing lines %d-%d of %d. Full output: %s"
                            (- total n -1) total total file)))))

(defun superchat-tools--doc-line (symbol)
  "The first line of SYMBOL's documentation, or empty."
  (let ((doc (condition-case nil (documentation symbol t) (error nil))))
    (if doc (car (split-string doc "\n")) "")))

(defun superchat-tools--fn-line (symbol &optional keys)
  "One line on function SYMBOL: its name, a * when a command, its keys, its doc."
  (let ((keys (or keys (mapconcat #'key-description (where-is-internal symbol nil nil t) " "))))
    (format "%s%s%s  %s" symbol (if (commandp symbol) "*" "")
            (if (string-empty-p keys) "" (format " [%s]" keys))
            (superchat-tools--doc-line symbol))))

(defun superchat-tools--fn-lines (lines what)
  "LINES about WHAT, at most 30, saying how many more there are."
  (concat (format "%s: %d\n" what (length lines))
          (string-join (seq-take lines 30) "\n")
          (when (> (length lines) 30)
            (format "\n… %d more; give a query or a longer prefix to narrow"
                    (- (length lines) 30)))))

(defun superchat-tools--describe-prefix (prefix query)
  "The public functions named PREFIX..., grouped, or those QUERY matches."
  (let ((inner (string-search "--" prefix)) (hidden 0) names)
    ;; Names with -- are internal by convention, yet some packages keep
    ;; their API there (telega--sendMessage): they are counted, and listed
    ;; when the prefix itself has --.
    (mapatoms (lambda (s) (let ((n (symbol-name s)))
                            (when (and (fboundp s) (string-prefix-p prefix n))
                              (if (or inner (not (string-search "--" n)))
                                  (push s names)
                                (cl-incf hidden))))))
    (setq names (sort names (lambda (a b) (string< a b))))
    (when query
      ;; Any word may match, in the name or the first doc line; the names
      ;; that match more of them come first.
      (let* ((case-fold-search t)
             (words (mapcar #'regexp-quote (split-string query "[ \t,]+" t)))
             (hits (lambda (s) (let ((text (concat (symbol-name s) " " (superchat-tools--doc-line s))))
                                 (seq-count (lambda (w) (string-match-p w text)) words)))))
        (setq names (mapcar #'car
                            (seq-sort-by #'cdr #'>
                                         (seq-filter (lambda (c) (> (cdr c) 0))
                                                     (mapcar (lambda (s) (cons s (funcall hits s))) names)))))))
    (cond
     ((null names) (format "No public function starts with %s%s." prefix
                           (if query (format " and matches %s" query) "")))
     ((or query (<= (length names) 30))
      (superchat-tools--fn-lines (mapcar #'superchat-tools--fn-line names)
                                (format "Functions of %s (* a command)" prefix)))
     (t (let ((groups nil))
          (dolist (s names)
            (let* ((rest (substring (symbol-name s) (length prefix)))
                   (cut (and (> (length rest) 1) (string-search "-" rest 1)))
                   (group (concat prefix (if cut (substring rest 0 (1+ cut)) rest))))
              (setf (alist-get group groups nil nil #'equal)
                    (1+ (alist-get group groups 0 nil #'equal)))))
          (concat (format "%d public functions start with %s, %d of them commands.\n"
                          (length names) prefix (seq-count #'commandp names))
                  (if (> hidden 0)
                      (format "%d more are named %s--..., internal by convention; give that prefix to list them.\n"
                              hidden (string-remove-suffix "-" prefix))
                    "")
                  (superchat-tools--fn-lines
                   (mapcar (lambda (g) (format "%s  %d" (car g) (cdr g)))
                           (sort groups (lambda (a b) (> (cdr a) (cdr b)))))
                   "Groups (describe one as the prefix, or give a query)")))))))

(defun superchat-tools--describe-buffer (name)
  "The major mode of buffer NAME and the commands its local keymap binds."
  (let ((buffer (or (get-buffer name) (error "No buffer named %s" name))) lines)
    (with-current-buffer buffer
      (when-let* ((map (current-local-map)))
        (map-keymap (lambda (event binding)
                      (when (and (symbolp binding) (commandp binding))
                        (push (superchat-tools--fn-line binding (key-description (vector event)))
                              lines)))
                    map))
      (concat (format "Buffer %s, in %s.\n" name major-mode)
              (superchat-tools--fn-lines (sort lines #'string<) "Commands its keymap binds")))))

(superchat-tool-define
 "describe" :class 'read :deferred t
 :description "Find what this Emacs can do, from its own documentation, before calling a function with eval_elisp: give a prefix (telega, telega-chatbuf-) for its public functions grouped, or with query those whose name or first doc line matches; a function for its arguments and documentation; or a buffer for its mode and the commands its keymap binds."
 :args '((:name "prefix" :type string :description "Package or name prefix")
         (:name "query" :type string :description "Words, any of which may match, within the prefix")
         (:name "function" :type string :description "A function's name")
         (:name "buffer" :type string :description "A buffer's name"))
 :function (lambda (args)
             (let ((function (plist-get args :function)))
               (cond
                (function
                 (let ((symbol (intern-soft function)))
                   (unless (and symbol (fboundp symbol)) (error "No function named %s" function))
                   (format "%S%s\n\n%s" (cons symbol (help-function-arglist symbol t))
                           (if (commandp symbol) "  (a command)" "")
                           (or (condition-case nil (documentation symbol) (error nil))
                               "No documentation."))))
                ((plist-get args :buffer) (superchat-tools--describe-buffer (plist-get args :buffer)))
                ((plist-get args :prefix)
                 (superchat-tools--describe-prefix (plist-get args :prefix) (plist-get args :query)))
                (t (error "Give one of the arguments prefix, function or buffer"))))))

(superchat-tool-define
 "shell" :class 'exec :async t
 :description "Run a shell command in the project directory, with no input: for outside programs (build, tests, git). Returns the end of its output, at most 2000 lines or the character limit (the whole output is then saved to a file the notice names), and its exit status. Never use it to read, list or search files (cat, head, tail, sed -n, ls, find, grep): use read (offset and limit for a range of lines; a directory is listed), find and grep (glob, ignore_case, context), which the user can see and judge. Act on the running Emacs with eval_elisp."
 :args '((:name "command" :type string :description "Command line" :required t)
         (:name "timeout" :type number :description "Seconds, default superchat-shell-seconds"))
 :function (lambda (args done)
             (let ((seconds (superchat-tools--number (plist-get args :timeout) superchat-shell-seconds))
                   (file nil) (spilled 0) (written 0))
               (superchat-tools--spawn
                (list shell-file-name "-c" (plist-get args :command))
                seconds
                (lambda (output why)
                  (let ((tail (superchat-tools--tail output file spilled)))
                    (funcall done (superchat-tools--noted
                                   (car tail)
                                   (list (cdr tail)
                                         (pcase why
                                           ('timeout (format "timed out after %s seconds and killed"
                                                             seconds))
                                           ('cut (format "output passed %d characters; the command was stopped"
                                                         written))
                                           (_ (format "exit status %s" why))))))))
                nil
                ;; Called in the process buffer: all but its tail goes to the file,
                ;; which may not grow without end (a command like `yes').
                (lambda ()
                  (let ((end (- (point-max) superchat-tool-max-chars))
                        (coding-system-for-write 'utf-8))
                    (unless file (setq file (make-temp-file "superchat-shell-")))
                    (cl-incf spilled (cl-count ?\n (buffer-substring-no-properties (point-min) end)))
                    (write-region (point-min) end file t 'silent)
                    (cl-incf written (- end (point-min)))
                    (delete-region (point-min) end)
                    (> written (* 200 superchat-tool-max-chars))))))))

(provide 'superchat-tools)
;;; superchat-tools.el ends here
