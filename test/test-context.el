;;; test-context.el --- tests for superchat-context -*- lexical-binding: t; -*-

;;; Code:

(require 'helper)
(require 'superchat-tape)
(require 'superchat-view)
(require 'superchat-context)

(defun superchat-test-context--write (file text)
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text)))

(defun superchat-test-context--project ()
  "A temporary project directory with a .git, as a scope."
  (let ((dir (file-name-as-directory (file-truename (make-temp-file "sc-proj-" t)))))
    (make-directory (expand-file-name ".git" dir))
    dir))

(defun superchat-test-context--at (text)
  "Index of TEXT in the prompt of timeline \"t\", or nil."
  (string-match-p (regexp-quote text) (superchat-context-system "t" "EXTRA-PART")))

(ert-deftest superchat-context-bare ()
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "hi" :scope "home")
   (let ((system (superchat-context-system "t")))
     (should (string-match-p "Superchat" system))
     (should-not (string-match-p "Rules of" system))
     (should-not (string-match-p "Skills" system))
     (should-not (string-match-p "Notes kept" system))
     (should-not (string-match-p "wrote this" system)))))

(ert-deftest superchat-context-says-the-working-directory ()
  (superchat-test-with-tape
   (let ((dir (superchat-test-context--project)))
     (unwind-protect
         (progn
           (superchat-tape-append "p" 'user "hi" :scope dir)
           (superchat-tape-append "d" 'user "hi" :scope "home" :data '(:directory "/d/"))
           (superchat-tape-append "h" 'user "hi" :scope "home" :data '(:origin (:buffer "*scratch*")))
           (should (string-match-p (regexp-quote (format "The working directory is %s:" dir))
                                   (superchat-context-system "p")))
           (should (string-match-p (regexp-quote "The working directory is /d/:")
                                   (superchat-context-system "d")))
           ;; None: it works in Emacs, from the buffer it came from; never ~.
           (let ((system (superchat-context-system "h")))
             (should (string-match-p "no working directory: it works in Emacs" system))
             (should (string-match-p "came from the buffer \\*scratch\\*" system))
             (should (string-match-p "ask where it is: do not search the disk" system))
             (should-not (string-search (expand-file-name "~/") system)))
           (should-not (string-match-p "working directory" (superchat-context-system "none"))))
       (delete-directory dir t)))))

(ert-deftest superchat-context-every-part-in-order ()
  (superchat-test-with-tape
   (let ((dir (superchat-test-context--project)))
     (unwind-protect
         (progn
           (superchat-test-context--write (concat dir "AGENTS.md") "RULES-TEXT")
           (superchat-test-context--write
            (concat superchat-directory "skills/pdf/SKILL.md")
            "---\nname: pdf\ndescription: Make PDFs\n---\nSKILL-BODY\n")
           (superchat-tape-append "t" 'user "hi" :scope dir
                                  :data '(:origin (:buffer "a.el" :line 3)))
           (superchat-tape-append "t" 'note "NOTE-BODY" :data '(:title "NOTE-TITLE"))
           (let ((parts (mapcar #'superchat-test-context--at
                                (list (format "The working directory is %s:" dir)
                                      "RULES-TEXT" "Make PDFs" "NOTE-TITLE"
                                      "a.el" "EXTRA-PART"))))
             (should (cl-every #'identity parts))
             (should (equal parts (sort (copy-sequence parts) #'<))))
           (should (string-match-p "SKILL.md" (superchat-context-system "t")))
           (should-not (string-match-p "SKILL-BODY" (superchat-context-system "t")))
           (should-not (string-match-p "NOTE-BODY" (superchat-context-system "t"))))
       (delete-directory dir t)))))

(ert-deftest superchat-context-home-rules-file ()
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "hi" :scope "home")
   (should-not (superchat-test-context--at "HOME-RULES"))
   (superchat-test-context--write (concat superchat-directory "AGENTS.md") "HOME-RULES")
   (should (superchat-test-context--at "HOME-RULES"))))

(ert-deftest superchat-context-frontmatter-rules ()
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "hi" :scope "home")
   (dolist (case '(("a" "---\nname: a\ndescription: Good one\n---\ndescription: in body\n")
                   ("b" "intro\n---\ndescription: not frontmatter\n---\n")
                   ("c" "---\nname: c\n---\ndescription: after the end\n")
                   ("d" "---\nname: d\ndescription: Dash line\n--- \ndescription: late\n---\n")
                   ("e" "---\nname: e\ndescription: never closed\n")))
     (superchat-test-context--write
      (concat superchat-directory "skills/" (car case) "/SKILL.md") (cadr case)))
   (let ((system (superchat-context-system "t")))
     (should (string-match-p "a: Good one" system))
     (should (string-match-p "b: no description" system))
     (should (string-match-p "c: no description" system))
     (should (string-match-p "d: Dash line" system))
     (should (string-match-p "e: no description" system))
     (should-not (string-match-p "in body\\|not frontmatter\\|after the end" system)))))

(ert-deftest superchat-context-notes-limit-and-scope ()
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "hi" :scope "/p/")
   (superchat-tape-append "o" 'note "OTHER-BODY" :scope "/q/" :data '(:title "OTHER-SCOPE"))
   (dotimes (i 12)
     (superchat-tape-append "t" 'note (concat "BODY-" (make-string 1000 ?x))
                            :data (list :title (format "PROJ-NOTE-%d" i))))
   (dotimes (i 3)
     (superchat-tape-append "h" 'note (concat "HOME-BODY-" (make-string 1000 ?y)) :scope "home"
                            :data (list :title (format "HOME-NOTE-%d" i))))
   (let* ((system (superchat-context-system "t"))
          (notes (substring system (string-match "Notes kept" system)))
          (body (substring notes (1+ (string-search "\n" notes)))))
     (should (<= (length body) 2000))
     (should (string-match-p "PROJ-NOTE-0" notes))
     (should (string-match-p "PROJ-NOTE-11" notes))
     (should (string-match-p "HOME-NOTE-2" notes))
     (should-not (string-match-p "BODY-xxx\\|HOME-BODY-yyy" system))
     (should-not (string-match-p "OTHER-SCOPE" system)))
   ;; Untitled note falls back to its first line, cut to 80 characters.
   (superchat-tape-append "h" 'note (concat "UNTITLED-" (make-string 120 ?z) "\nSECOND-LINE")
                          :scope "home")
   (let ((system (superchat-context-system "t")))
     (should (string-match-p "UNTITLED-zzz" system))
     (should-not (string-match-p "SECOND-LINE" system))
     (should (string-match-p "characters cut\\]" system))))
  ;; Titles exceeding 2000 characters keep the newest and count the rest.
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "hi" :scope "/p/")
   (dotimes (i 20)
     (superchat-tape-append "t" 'note "body"
                            :data (list :title (format "TITLE-%02d-%s" i (make-string 120 ?a)))))
   (let* ((system (superchat-context-system "t"))
          (notes (substring system (string-match "Notes kept" system)))
          (body (substring notes (1+ (string-search "\n" notes)))))
     (should (<= (length body) 2000))
     (should (string-match-p "TITLE-19-" body))
     (should-not (string-match-p "TITLE-00-" body))
     (should (string-match-p "\\[[0-9]+ earlier notes left out; search with recall\\]" body)))))

(ert-deftest superchat-context-origin-is-the-latest-user-entry ()
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "one" :scope "home" :data '(:origin (:buffer "old.el")))
   (superchat-tape-append "t" 'user "two")
   (should-not (string-match-p "old.el" (superchat-context-system "t")))
   (superchat-tape-append "t" 'user "three" :data '(:origin (:buffer "new.el" :mode "emacs-lisp-mode")))
   (should (string-match-p "new.el.*emacs-lisp-mode" (superchat-context-system "t")))))

(ert-deftest superchat-context-a-timeline-with-no-entry-has-no-rules-and-no-notes ()
  (superchat-test-with-tape
   (let ((default-directory (file-name-as-directory (make-temp-file "sc-ctx-" t))))
     (unwind-protect
         (progn
           (superchat-test-context--write (concat default-directory "AGENTS.md") "HERE-RULES")
           (superchat-test-context--write (concat superchat-directory "AGENTS.md") "HOME-RULES")
           (superchat-tape-append "h" 'note "HOME-NOTE" :scope "home")
           (superchat-tape-append "p" 'note "PROJECT-NOTE" :scope "/p/")
           (let ((system (superchat-context-system "empty" "EXTRA-PART"))
                 (case-fold-search nil))
             (should (string-match-p "Superchat" system))
             (should (string-match-p "EXTRA-PART" system))
             (should-not (string-match-p "RULES\\|Rules of\\|NOTE\\|Notes kept" system))))
       (delete-directory default-directory t)))))

(ert-deftest superchat-context-the-base-instructions-are-at-most-40-lines ()
  (superchat-test-with-tape
   (should (<= (length (split-string (superchat-context-system "empty") "\n")) 40))))

(ert-deftest superchat-context-the-base-instructions-ask-for-calls-together ()
  (superchat-test-with-tape
   (should (string-search "Calls that do not wait on each other go in one response"
                          (superchat-context-system "empty")))))

(provide 'test-context)
;;; test-context.el ends here

(ert-deftest superchat-context-a-project-skill-hides-the-users-and-many-collapse ()
  (superchat-test-with-tape
   (let ((dir (superchat-test-context--project)))
     (unwind-protect
         (progn
           (superchat-tape-append "p" 'user "hi" :scope dir)
           (superchat-test-context--write (concat superchat-directory "skills/pdf/SKILL.md")
                                          "---\ndescription: USER-PDF\n---\n")
           (superchat-test-context--write (concat superchat-directory "skills/mine/SKILL.md")
                                          "---\ndescription: Only the user's\n---\n")
           (superchat-test-context--write (concat dir ".superchat/skills/pdf/SKILL.md")
                                          "---\ndescription: PROJECT-PDF\n---\n")
           (let ((system (superchat-context-system "p")))
             (should (string-match-p "pdf: PROJECT-PDF" system))
             (should-not (string-match-p "USER-PDF" system))
             (should (string-match-p "mine: Only the user's" system)))
           ;; Above the limit: one line that says how to find them.
           (let ((superchat-context-skills-listed 1))
             (let ((system (superchat-context-system "p")))
               (should (string-match-p "There are 2 skills, each a SKILL.md under" system))
               (should-not (string-match-p "pdf: " system)))))
       (delete-directory dir t)))))

(ert-deftest superchat-context-the-base-names-the-memory-tools ()
  (superchat-test-with-tape
   (superchat-tape-append "t" 'user "hi" :scope "home")
   (let ((system (superchat-context-system "t")))
     (should (string-search "The `recall` tool" system))
     (should-not (string-search "load them with" system)))))

(ert-deftest superchat-context-an-interface-becomes-tools-that-fill-values ()
  (superchat-test-with-tape
    (let* ((dir (expand-file-name "skills/sk/" superchat-directory)))
      (make-directory dir t)
      (with-temp-file (expand-file-name "SKILL.md" dir) (insert "---\nname: sk\ndescription: Test.\n---\nBody.\n"))
      (with-temp-file (expand-file-name "interface.eld" dir)
        (insert "((:name \"add\" :class read :doc \"Add.\" :args ((:name \"a\" :type number) (:name \"b\" :type number)) :code \"(+ a b)\")
 (:name \"say\" :class write :args ((:name \"text\" :type string)) :code \"(concat \\\"<\\\" text \\\">\\\")\")
 (:name \"Bad Name\" :class read :code \"1\")
 (:name \"noclass\" :code \"1\"))"))
      (superchat-tape-append "t" 'user "go" :scope "home")
      (unwind-protect
          (progn
            (superchat-context-interfaces "t")
            (should (equal (superchat-tool-skill-tools "sk") '("sk__add" "sk__say")))
            (should (string-match-p "- sk: Test\\. .*; 2 tools: load_tools sk" (superchat-context-system "t")))
            (should (equal (plist-get (car (superchat-tool-specs '("sk__add"))) :description) "Add."))
            (let ((add '((:name "a" :type number) (:name "b" :type number)))
                  (say '((:name "text" :type string))))
              (should (equal (eval (superchat-context--fill "(+ a b)" add '(:a 2 :b 3)) t) 5))
              ;; A string goes in as a value: code in it is never run.
              (should (equal (eval (superchat-context--fill "(concat \"<\" text \">\")" say
                                                            '(:text "(kill-emacs)"))
                                   t)
                             "<(kill-emacs)>"))
              (should-error (superchat-context--fill "(+ a b)" add '(:a "2" :b 3)))))
        (dolist (n (superchat-tool-skill-tools)) (superchat-tool-remove n))))))

(ert-deftest superchat-context-an-interface-tool-prints-shared-values-with-labels ()
  ;; A value that shares a part with itself printed once for each way to
  ;; reach it, and froze Emacs.
  (superchat-test-with-tape
    (let ((dir (expand-file-name "skills/sk/" superchat-directory)))
      (make-directory dir t)
      (with-temp-file (expand-file-name "SKILL.md" dir) (insert "---\nname: sk\ndescription: Test.\n---\nBody.\n"))
      (with-temp-file (expand-file-name "interface.eld" dir)
        (prin1 (list (list :name "tree" :class 'read
                           :code "(let ((n (record 'leaf 1))) (dotimes (_ 26) (setq n (record 'pair n n))) n)"))
               (current-buffer)))
      (superchat-tape-append "t" 'user "go" :scope "home")
      (unwind-protect
          (progn
            (superchat-context-interfaces "t")
            (let (entry)
              (superchat-tool-call "t" '(:id "i1" :name "sk__tree" :args nil) (lambda (e) (setq entry e)))
              (superchat-test-wait (lambda () entry))
              (should-not (plist-get (plist-get entry :data) :error))
              (should (string-search "#1=" (plist-get entry :text)))
              (should (string-search "#1#" (plist-get entry :text)))))
        (dolist (n (superchat-tool-skill-tools)) (superchat-tool-remove n))))))
