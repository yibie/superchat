;;; test-workflow.el --- tests for superchat-workflow -*- lexical-binding: t; -*-

;;; Code:

(require 'helper)
(require 'superchat-tape)
(require 'superchat-agent)
(require 'superchat-workflow)

(defmacro superchat-test-workflow--with (&rest body)
  "BODY with a Tape and `default-directory' a temporary directory."
  (declare (indent 0))
  `(superchat-test-with-tape
     (let ((default-directory (file-name-as-directory (make-temp-file "sc-wf-" t))))
       (unwind-protect (progn ,@body)
         (delete-directory default-directory t)))))

(defun superchat-test-workflow--write (name text)
  "Write the workflow NAME with TEXT; return its file."
  (let ((file (expand-file-name (concat name ".org")
                                (expand-file-name "workflows/" superchat-directory))))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert text))
    file))

(defun superchat-test-workflow--run (workflow input &rest keys)
  "Run WORKFLOW on INPUT with KEYS and wait; return what ON-DONE got."
  (let (result)
    (apply #'superchat-workflow-run workflow input
           :on-done (lambda (r) (setq result r)) keys)
    (superchat-test-wait (lambda () result) 5)
    result))

(ert-deftest superchat-workflow-lists-the-files-with-their-description ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "research" "#+description: Look things up\n* Search $input\n")
    (superchat-test-workflow--write "plain" "* One\n")
    (should (equal (mapcar (lambda (w) (list (plist-get w :name) (plist-get w :description)))
                           (superchat-workflow-list))
                   '(("plain" nil) ("research" "Look things up"))))))

(ert-deftest superchat-workflow-steps-are-the-top-level-headings ()
  (superchat-test-workflow--with
    (let ((file (superchat-test-workflow--write
                 "w" (concat "#+description: d\n"
                             "* @m1 First $input\n"
                             ":PROPERTIES:\n:X: 1\n:END:\nMore words.\n** Sub\nsub text\n"
                             "* Off :skip:\n"
                             "* #notes.txt Second\n"
                             "* Date\n#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n"
                             "* List\n#+begin_src sh\nls\n#+end_src\n"))))
      (let ((steps (superchat-workflow-steps file)))
        (should (equal (mapcar (lambda (s) (plist-get s :kind)) steps)
                       '(prompt prompt lisp shell)))
        (should (equal (plist-get (nth 0 steps) :model) "m1"))
        (should (equal (plist-get (nth 0 steps) :text)
                       "First $input\n\nMore words.\n** Sub\nsub text"))
        (should (equal (plist-get (nth 1 steps) :file) "notes.txt"))
        (should (equal (plist-get (nth 2 steps) :code) "(+ 1 2)\n"))))))

(ert-deftest superchat-workflow-a-block-in-another-language-is-an-error ()
  (superchat-test-workflow--with
    (let ((file (superchat-test-workflow--write
                 "w" "* Py\n#+begin_src python\nprint(1)\n#+end_src\n")))
      (should-error (superchat-workflow-steps file)))))

(ert-deftest superchat-workflow-prompt-steps-pass-their-output-on ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write
     "w" "* @m2 Find $input\n* Sum up $result and $step1 on $date\n")
    (superchat-test-script (list '(:text "found it") '(:text "summed"))
      (let ((result (superchat-test-workflow--run "w" "cats")))
        (should (equal result '(:status done :output "summed")))
        (let ((requests (reverse superchat-test-requests)))
          (should (equal (plist-get (car requests) :model) "m2"))
          (should (string-match-p
                   (regexp-quote (format "Sum up found it and found it on %s"
                                         (format-time-string "%F")))
                   (format "%S" (plist-get (cadr requests) :messages)))))))))

(ert-deftest superchat-workflow-code-runs-only-when-allowed ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write
     "w" "* Add\n#+begin_src emacs-lisp\n(concat input \"!\")\n#+end_src\n")
    (let* ((asked nil)
           (superchat-default-level 'auto)
           (superchat-permission-ask-function
            (lambda (tool summary) (push (list tool summary) asked) 'deny)))
      (should (equal (superchat-test-workflow--run "w" "hi") '(:status refused)))
      ;; Asked although the level is auto, with the code itself.
      (should (equal (caar asked) "workflow"))
      (should (string-match-p "(concat input" (cadar asked))))
    (let ((superchat-permission-ask-function (lambda (_tool _summary) 'allow)))
      (let* ((result nil)
             (tape (superchat-workflow-run "w" "hi" :on-done (lambda (r) (setq result r)))))
        (superchat-test-wait (lambda () result))
        (should (equal result '(:status done :output "hi!")))
        (should (seq-find (lambda (e) (equal (plist-get (plist-get e :data) :output) "hi!"))
                          (superchat-tape-entries :tape tape :kinds '(event))))))))

(ert-deftest superchat-workflow-unattended-code-never-runs ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* X\n#+begin_src sh\necho no\n#+end_src\n")
    (let ((superchat-permission-ask-function (lambda (&rest _) (error "Asked"))))
      (should (equal (superchat-test-workflow--run "w" nil :unattended t)
                     '(:status refused))))))

(ert-deftest superchat-workflow-shell-output-and-failure ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write
     "ok" "* Echo\n#+begin_src sh\necho \"$input\"\n#+end_src\n")
    (superchat-test-workflow--write
     "bad" "* Fail\n#+begin_src sh\nexit 3\n#+end_src\n* Never\n")
    (let ((superchat-permission-ask-function (lambda (&rest _) 'allow)))
      (should (equal (superchat-test-workflow--run "ok" "hello")
                     '(:status done :output "hello\n")))
      ;; The prompt after the failure is never asked: no model is scripted.
      (let ((result (superchat-test-workflow--run "bad" nil)))
        (should (equal (plist-get result :status) 'failed))
        (should (equal (plist-get result :step) 1))
        (should (string-match-p "exit status 3" (plist-get result :error)))))))

(ert-deftest superchat-workflow-a-failed-run-stops-it ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* One\n* Two\n")
    (superchat-test-script (list '(:error "boom"))
      (let ((result (superchat-test-workflow--run "w" nil)))
        (should (equal (plist-get result :status) 'failed))
        (should (= 1 (length superchat-test-requests)))))))

(ert-deftest superchat-workflow-run-workflow-tool-answers-with-the-output ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "greet" "#+description: Say hi\n* Hi $input\n")
    (should (string-match-p "greet: Say hi"
                            (plist-get (seq-find (lambda (s) (equal (plist-get s :name) "run_workflow"))
                                                 (superchat-tool-specs '("run_workflow")))
                                       :description)))
    (superchat-test-script (list '(:text "hello Ann"))
      (let ((superchat-default-level 'auto) entry)
        (superchat-tape-append "t" 'user "go" :scope "home")
        (superchat-tool-call "t" '(:id "c" :name "run_workflow" :args (:name "greet" :input "Ann"))
                             (lambda (e) (setq entry e)))
        (superchat-test-wait (lambda () entry))
        (should (equal (plist-get entry :text) "hello Ann"))))))

(defvar superchat-test-workflow--pwned nil)

;; The code asked about is the code that runs: values come in as data.
(ert-deftest superchat-workflow-values-are-not-pasted-into-code ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write
     "lisp" "* L\n#+begin_src emacs-lisp\n(concat \"$input\" input)\n#+end_src\n")
    (superchat-test-workflow--write
     "sh" "* S\n#+begin_src sh\necho \"$input\"\n#+end_src\n")
    (let ((superchat-permission-ask-function (lambda (&rest _) 'allow))
          (evil "\" (setq superchat-test-workflow--pwned t) \"; echo pwned"))
      (should (equal (plist-get (superchat-test-workflow--run "lisp" evil) :output)
                     (concat "$input" evil)))
      (should-not superchat-test-workflow--pwned)
      (should (equal (plist-get (superchat-test-workflow--run "sh" evil) :output)
                     (concat evil "\n"))))))

(ert-deftest superchat-workflow-a-step-that-cannot-start-fails-it ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* One\n* #missing.txt Two\n* Three\n")
    (superchat-test-script (list '(:text "one"))
      (let ((result (superchat-test-workflow--run "w" nil)))
        (should (equal (plist-get result :status) 'failed))
        (should (equal (plist-get result :step) 2))
        (should (= 1 (length superchat-test-requests)))))))

(ert-deftest superchat-workflow-variables-next-to-other-letters ()
  (should (equal (superchat-workflow--fill "$input的 $inputs $step1x $cost" "猫" '("a"))
                 "猫的 $inputs ax $cost")))

(ert-deftest superchat-workflow-stop-ends-it-cancelled ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* S\n#+begin_src sh\nsleep 5\n#+end_src\n")
    (let ((superchat-permission-ask-function (lambda (&rest _) 'allow)) result)
      (let ((tape (superchat-workflow-run "w" nil :on-done (lambda (r) (push r result)))))
        (superchat-workflow-stop tape)
        (superchat-workflow-stop tape)
        (superchat-test-wait (lambda () result))
        (should (equal result '((:status cancelled))))))))

(ert-deftest superchat-workflow-the-tool-takes-names-only ()
  (superchat-test-workflow--with
    (let ((file (superchat-test-workflow--write "w" "* Hi\n")) entry)
      (superchat-tape-append "t" 'user "go" :scope "home")
      (let ((superchat-default-level 'auto))
        (superchat-tool-call "t" `(:id "c" :name "run_workflow" :args (:name ,file))
                             (lambda (e) (setq entry e))))
      (superchat-test-wait (lambda () entry))
      (should (eq (plist-get (plist-get entry :data) :error) t)))))

(ert-deftest superchat-workflow-stop-during-a-prompt-step ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* Ask\n* Never\n")
    (let ((superchat-test-async t) result)
      (superchat-test-script (list '(:text "late"))
        (let ((tape (superchat-workflow-run "w" nil :on-done (lambda (r) (push r result)))))
          (superchat-workflow-stop tape)
          (superchat-test-wait (lambda () result))
          (superchat-test-drain)
          (should (equal result '((:status cancelled)))))))))

(ert-deftest superchat-workflow-run-file-says-cancelled ()
  (superchat-test-workflow--with
    (let ((file (superchat-test-workflow--write "w" "* S\n#+begin_src sh\nsleep 5\n#+end_src\n"))
          (superchat-permission-ask-function (lambda (&rest _) 'allow))
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (f &rest args) (push (apply #'format f args) messages))))
        (superchat-workflow-run-file file nil)
        (superchat-workflow-stop (caar superchat-workflow--stops))
        (superchat-test-wait (lambda () (seq-find (lambda (m) (string-match-p "cancelled" m))
                                                  messages)))))))

(ert-deftest superchat-workflow-a-quit-ends-it ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* Q\n#+begin_src emacs-lisp\n(signal 'quit nil)\n#+end_src\n")
    (let ((superchat-permission-ask-function (lambda (&rest _) 'allow)))
      (should (equal (superchat-test-workflow--run "w" nil) '(:status failed :step 1 :error "Quit")))
      (should-not superchat-workflow--stops))
    (let ((superchat-permission-ask-function (lambda (&rest _) (signal 'quit nil))))
      (should (equal (superchat-test-workflow--run "w" nil) '(:status refused)))
      (should-not superchat-workflow--stops))))

(ert-deftest superchat-workflow-small-edges ()
  (should (equal (superchat-workflow--fill "$step0 $step2" nil '("a")) "$step0 $step2"))
  (superchat-test-workflow--with
    (superchat-test-workflow--write "empty" "no heading\n")
    (should-error (superchat-workflow-run "empty" nil) :type 'user-error)
    (superchat-test-workflow--write "slow" "* S\n#+begin_src sh\nsleep 5\n#+end_src\n")
    (let ((superchat-permission-ask-function (lambda (&rest _) 'allow))
          (superchat-shell-seconds 0.2))
      (should (string-match-p "Stopped after"
                              (plist-get (superchat-test-workflow--run "slow" nil) :error))))))

(ert-deftest superchat-workflow-the-tool-runs-in-the-caller-scope ()
  (superchat-test-workflow--with
    (superchat-test-workflow--write "w" "* Hi\n")
    (superchat-test-script (list '(:text "hi"))
      (let ((superchat-default-level 'auto) entry)
        (superchat-tape-append "t" 'user "go" :scope "/proj/")
        (superchat-tool-call "t" '(:id "c" :name "run_workflow" :args (:name "w"))
                             (lambda (e) (setq entry e)))
        (superchat-test-wait (lambda () entry))
        (should (seq-find (lambda (e) (and (equal (plist-get e :scope) "/proj/")
                                           (not (equal (plist-get e :tape) "t"))))
                          (superchat-tape-entries :kinds '(event user))))))))

(provide 'test-workflow)
;;; test-workflow.el ends here
