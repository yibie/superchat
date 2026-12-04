;;; test-recall.el --- tests for superchat-recall -*- lexical-binding: t; -*-

;;; Code:

(require 'helper)
(require 'superchat-tape)
(require 'superchat-permission)
(require 'superchat-recall)

(defmacro superchat-test-recall--with (&rest body)
  "Run BODY on timeline \"t\" (scope \"/p/\", level auto)."
  (declare (indent 0))
  `(superchat-test-with-tape
     (superchat-tape-append "t" 'user "the ferret plan" :scope "/p/")
     (superchat-permission-set "t" 'auto)
     ,@body))

(defun superchat-test-recall--call (name &rest args)
  "The tool entry of NAME called with ARGS."
  (let (entry)
    (superchat-tool-call "t" (list :id "c" :name name :args args) (lambda (e) (setq entry e)))
    entry))

(defun superchat-test-recall--ok (name &rest args)
  "Text of a call that must succeed."
  (let ((e (apply #'superchat-test-recall--call name args)))
    (should-not (plist-get (plist-get e :data) :error))
    (plist-get e :text)))

(defun superchat-test-recall--err (name &rest args)
  "Text of a call that must fail."
  (let ((e (apply #'superchat-test-recall--call name args)))
    (should (eq t (plist-get (plist-get e :data) :error)))
    (plist-get e :text)))

(ert-deftest superchat-test-recall-note-replaces-and-retires-separately-from-sources ()
  (superchat-test-recall--with
    (should (string-match-p "replaces" (plist-get (car (superchat-tool-specs '("note"))) :description)))
    (superchat-test-recall--ok "note" :title "deploy" :text "Mondays" :sources "1")
    (let* ((old (plist-get (car (superchat-view 'notes :scope "/p/")) :id))
           (home-note (plist-get (superchat-tape-append "h" 'note "home fact" :scope "home"
                                                        :data '(:title "h"))
                                 :id)))
      ;; Citing a note in sources is evidence only and keeps both active (plus home-note).
      (superchat-test-recall--ok "note" :title "related" :text "See deploy"
                                 :sources (number-to-string old))
      (should (= 3 (length (superchat-view 'notes :scope "/p/"))))
      ;; Cross-scope or non-note replaces is refused.
      (superchat-test-recall--err "note" :title "x" :text "y"
                                  :replaces (number-to-string home-note))
      (superchat-test-recall--err "note" :title "x" :text "y" :replaces "1")
      ;; Explicit replaces supersedes same-scope note.
      (superchat-test-recall--ok "note" :title "deploy" :text "Fridays" :sources "1"
                                 :replaces (number-to-string old))
      (should (equal (mapcar (lambda (e) (plist-get e :text)) (superchat-view 'notes :scope "/p/"))
                     '("Fridays" "See deploy" "home fact")))
      ;; Retire hides the target without leaving a new active note.
      (let ((cur (plist-get (car (superchat-view 'notes :scope "/p/")) :id)))
        (should (string-match-p "Retired as #"
                                (superchat-test-recall--ok "note" :text "obsolete"
                                                           :replaces (number-to-string cur)
                                                           :retire t)))
        (should (equal (mapcar (lambda (e) (plist-get e :text)) (superchat-view 'notes :scope "/p/"))
                       '("See deploy" "home fact")))))))

(ert-deftest superchat-test-recall-forwards-filters-tape-and-window ()
  (superchat-test-recall--with
    (let* ((u1 (plist-get (superchat-tape-append "other" 'user "past hello" :scope "/p/") :id))
           (big (plist-get (superchat-tape-append "other" 'tool (make-string 700 ?z) :scope "/p/") :id))
           (_ (superchat-tape-append "other" 'assistant "past bye" :scope "/p/")))
      (superchat-tape-append "t" 'note "ferret note" :data '(:title "fn"))
      ;; kinds + around=0 filter hits and skip neighbours.
      (let ((only-notes (superchat-test-recall--ok "recall" :view "search" :query "ferret"
                                                   :kinds "note" :around "0")))
        (should (string-match-p "ferret note" only-notes))
        (should-not (string-match-p "the ferret plan" only-notes)))
      (superchat-test-recall--err "recall" :view "search" :query "ferret" :kinds "bogus")
      ;; tape reads another timeline's conversation.
      (let ((other-conv (superchat-test-recall--ok "recall" :view "conversation" :tape "other")))
        (should (string-match-p "past hello" other-conv))
        (should (string-match-p "past bye" other-conv)))
      ;; window reads around an id, and around=0 returns a full tool entry without 400-char cut.
      (let ((win (superchat-test-recall--ok "recall" :view "window" :id (number-to-string u1) :around "1"))
            (one (superchat-test-recall--ok "recall" :view "window" :id (number-to-string big) :around "0")))
        (should (string-match-p "past hello" win))
        (should (string-search (make-string 700 ?z) one))))
    ;; search keeps best BM25 hit even when it has the smallest id and output exceeds 6000 chars.
    (superchat-tape-append "t" 'user (concat "quux quux quux TOP-HIT " (make-string 1000 ?.)))
    (dotimes (i 8)
      (superchat-tape-append "t" 'user (format "filler %d with quux once %s" i (make-string 1200 ?.))))
    (let ((text (superchat-test-recall--ok "recall" :view "search" :query "quux" :around "0")))
      (should (string-match-p "TOP-HIT" text))
      (should (string-match-p "lower-ranked entries left out" text)))))

(ert-deftest superchat-test-recall-views ()
  (superchat-test-recall--with
    (superchat-tape-append "t" 'anchor "sum" :data '(:name "plans" :summary "sum" :next ""))
    (superchat-tape-append "t" 'assistant "ferret ok")
    (superchat-tape-append "other" 'user "elsewhere ferret" :scope "/q/")
    (let ((note (superchat-tape-append "t" 'note "kept" :data '(:title "k") :refs '(1))))
      (should (string-match-p "ferret ok" (superchat-test-recall--ok "recall" :view "conversation")))
      (should (string-match-p "ferret ok" (superchat-test-recall--ok "recall" :view "topic" :name "plans")))
      (let ((hits (superchat-test-recall--ok "recall" :view "search" :query "ferret")))
        (should (string-match-p "the ferret plan" hits))
        (should-not (string-match-p "elsewhere" hits)))
      (should (string-match-p "sum" (superchat-test-recall--ok "recall" :view "timelines" :limit "1")))
      (should (string-match-p "kept" (superchat-test-recall--ok "recall" :view "notes")))
      (should (string-match-p "the ferret plan"
                              (superchat-test-recall--ok "recall" :view "sources"
                                                         :id (format "%d" (plist-get note :id))))))))

(ert-deftest superchat-test-recall-limit-and-unknown ()
  (superchat-test-recall--with
    (dotimes (_ 30) (superchat-tape-append "t" 'assistant (make-string 400 ?x)))
    (let ((text (superchat-test-recall--ok "recall" :view "conversation")))
      (should (<= (length text) 6000))
      (should (string-match-p "earlier entries left out" text)))
    (should (string-match-p "Unknown view" (superchat-test-recall--err "recall" :view "nope")))))

(ert-deftest superchat-test-recall-description-lists-new-view ()
  (unwind-protect
      (progn
        (superchat-view-define 'zebra-test #'ignore ":x. A view defined after loading.")
        (let ((spec (car (superchat-tool-specs '("recall")))))
          (should (string-match-p "zebra-test" (plist-get spec :description)))))
    (superchat-view-remove 'zebra-test)))

(ert-deftest superchat-test-recall-tape-query ()
  (superchat-test-recall--with
    (should (equal "[1,\"user\"]"
                   (superchat-test-recall--ok "tape_query" :sql "SELECT id, kind FROM entry WHERE kind = 'user'")))
    (dotimes (_ 250) (superchat-tape-append "t" 'event "e"))
    (let ((lines (split-string (superchat-test-recall--ok "tape_query" :sql "SELECT id FROM entry") "\n")))
      (should (= 201 (length lines)))
      (should (string-match-p "more rows left out" (car (last lines)))))
    (let* ((start (float-time))
           (text (superchat-test-recall--ok
                  "tape_query" :sql "WITH RECURSIVE n(i) AS (SELECT 1 UNION ALL SELECT i+1 FROM n WHERE i < 100000) SELECT i FROM n;
"))
           (lines (split-string text "\n")))
      (should (< (- (float-time) start) 2))
      (should (= 201 (length lines)))
      (should (string-match-p "more rows left out" (car (last lines)))))
    (should (equal "[1]" (superchat-test-recall--ok "tape_query" :sql "SELECT 1 -- c")))
    (should (equal "[2]" (superchat-test-recall--ok "tape_query" :sql "-- first\nSELECT 2")))
    (superchat-test-recall--err "tape_query" :sql "DELETE FROM entry")
    (superchat-test-recall--err "tape_query" :sql "SELECT * FROM nothing_here")
    (should (= 251 (caar (superchat-tape-select "SELECT COUNT(*) FROM entry WHERE kind = 'event'"))))))

(ert-deftest superchat-test-recall-note ()
  (superchat-test-recall--with
    (let ((assistant (superchat-tape-append "t" 'assistant "the answer")))
      (should (string-match-p "Note saved as #"
                              (superchat-test-recall--ok
                               "note" :title "T" :text "ferrets win"
                               :sources (format "1, %d" (plist-get assistant :id)))))
      (let ((n (car (superchat-tape-entries :kinds '(note)))))
        (should (equal "T" (plist-get (plist-get n :data) :title)))
        (should (equal (list 1 (plist-get assistant :id)) (plist-get n :refs)))
        (should (equal "t" (plist-get n :tape)))
        (should (string-match-p "the answer"
                                (superchat-test-recall--ok "recall" :view "sources" :id (plist-get n :id)))))
      (should (string-match-p "ferrets win" (superchat-test-recall--ok "recall" :view "notes")))
      (should (string-match-p "999" (superchat-test-recall--err "note" :title "x" :text "y" :sources "1,999")))
      (should (= 1 (length (superchat-tape-entries :kinds '(note))))))))

(ert-deftest superchat-test-recall-one-huge-entry-is-cut-to-the-limit ()
  (superchat-test-recall--with
    (superchat-tape-append "t" 'note (make-string 30000 ?n) :data '(:title "big"))
    (let ((text (superchat-test-recall--ok "recall" :view "notes")))
      (should (<= (length text) 6000))
      (should (string-match-p "characters cut" text)))))

(ert-deftest superchat-recall-note-on-a-new-timeline-takes-the-scope ()
  (superchat-test-with-tape
    (let ((note (superchat-recall-note "fresh" "T" "kept" '(1) "/p/")))
      (should (eq (plist-get note :kind) 'note))
      (should (equal (plist-get note :scope) "/p/"))
      (should (equal (plist-get note :refs) '(1)))
      (should (equal (plist-get (plist-get note :data) :title) "T")))
    (should-error (superchat-recall-note "other" "T" "no scope"))))

(ert-deftest superchat-recall-memory-is-offered-and-the-query-loaded ()
  (superchat-test-recall--with
    (let ((offered (superchat-tool-offered "t")))
      (should (member "recall" offered))
      (should (member "note" offered))
      (should-not (member "tape_query" offered)))))

(provide 'test-recall)
;;; test-recall.el ends here
