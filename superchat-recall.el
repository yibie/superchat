;;; superchat-recall.el --- The tools the model uses on the Tape -*- lexical-binding: t; -*-

;;; Commentary:
;; recall, tape_query and note.  Nothing here keeps state of its own.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'superchat)
(require 'superchat-tools)
(require 'superchat-view)

(defconst superchat-recall--max-chars 6000
  "Longest text `recall' returns.")

(defconst superchat-recall--max-rows 200
  "Most rows `tape_query' returns.")

(defconst superchat-recall--kinds '(user assistant tool anchor note timer inbox event)
  "Valid entry kinds accepted by `recall''s `kinds' argument.")

(defun superchat-recall--scope ()
  "The scope of the current timeline."
  (plist-get (car (superchat-tape-entries :tape superchat-tool-tape :limit 1 :newest t))
             :scope))

(defun superchat-recall--parse-kinds (text)
  "Split comma- or space-separated kind names TEXT into validated symbols."
  (mapcar (lambda (s)
            (let ((sym (intern s)))
              (unless (memq sym superchat-recall--kinds) (error "Unknown kind: %s" s))
              sym))
          (split-string text "[, \t]+" t)))

(defun superchat-recall--view (args)
  "Run the view named in ARGS for the current timeline and scope; text."
  (let ((view (intern (plist-get args :view)))
        (params (list :scope (superchat-recall--scope)
                      :tape (or (plist-get args :tape) superchat-tool-tape))))
    (dolist (key '(:query :name :id :limit :around :kinds))
      (when-let* ((value (plist-get args key)))
        (setq params (plist-put params key
                                (cond ((memq key '(:id :limit :around))
                                       (superchat-tools--number value nil))
                                      ((eq key :kinds) (superchat-recall--parse-kinds value))
                                      (t value))))))
    (superchat-view-render (apply #'superchat-view view params)
                           superchat-recall--max-chars (eq view 'search))))

(defun superchat-recall--query (args)
  "Rows of the read-only SQL in ARGS as JSON lines.
The limit is part of the statement, so a runaway query stops at the database."
  (let* ((sql (string-trim-right (plist-get args :sql) "[ \t\n;]+"))
         (rows (superchat-tape-select
                (format "SELECT * FROM (%s\n) LIMIT %d" sql (1+ superchat-recall--max-rows))))
         (lines (mapcar (lambda (row) (json-serialize (vconcat row) :null-object nil))
                        (take superchat-recall--max-rows rows))))
    (string-join
     (append lines
             (and (nthcdr superchat-recall--max-rows rows) (list "[more rows left out]"))
             (and (null rows) (list "[no rows]")))
     "\n")))

(defun superchat-recall-note (tape title text &optional refs scope replaces retire)
  "Append a note TITLE, TEXT citing entry ids REFS to timeline TAPE.
SCOPE is needed only when TAPE has no entry yet.  REPLACES names same-scope
note ids superseded by this entry; non-nil RETIRE retires them without staying
active.  The model and the person write notes through this one function."
  (let ((data (append (and (stringp title) (not (string-empty-p title)) (list :title title))
                      (and replaces (list :replaces replaces))
                      (and retire (list :retire t)))))
    (superchat-tape-append tape 'note text :data data :refs refs :scope scope)))

(defun superchat-recall--ids (text)
  "Parse comma- or space-separated entry ids in TEXT, checking they exist."
  (let* ((ids (mapcar #'string-to-number (split-string (or text "") "[, \t]+" t)))
         (bad (cl-remove-if #'superchat-tape-get ids)))
    (when bad (error "Not entries: %s" (mapconcat #'number-to-string bad ", ")))
    ids))

(defun superchat-recall--note (args)
  "Append the note described by ARGS to the current timeline; one line."
  (let* ((scope (superchat-recall--scope))
         (title (plist-get args :title))
         (retire (and (plist-get args :retire) (not (eq (plist-get args :retire) :false))))
         (sources (superchat-recall--ids (plist-get args :sources)))
         (replaces (superchat-recall--ids (plist-get args :replaces))))
    (dolist (id replaces)
      (let ((e (superchat-tape-get id)))
        (unless (and (eq (plist-get e :kind) 'note) (equal (plist-get e :scope) scope))
          (error "Cannot replace #%d: not a note of this scope" id))))
    (if retire
        (unless replaces (error "Retiring a note requires replaces"))
      (when (or (null title) (string-empty-p title)) (error "Note requires a title")))
    (format (if retire "Retired as #%d." "Note saved as #%d.")
            (plist-get (superchat-recall-note superchat-tool-tape title
                                              (plist-get args :text) sources nil replaces retire)
                       :id))))

(superchat-tool-define
 "recall" :class 'read :function #'superchat-recall--view
 :description
 (lambda ()
   (concat "Recall from the Tape, which holds everything that happened in every conversation. "
           "Give the name of a view and its arguments; at most 6000 characters come back. Views:\n"
           (mapconcat (lambda (v) (format "%s: %s" (car v) (cdr v)))
                      (superchat-view-names) "\n")))
 :args '((:name "view" :type string :description "Name of the view" :required t)
         (:name "query" :type string :description "Text to search for")
         (:name "name" :type string :description "Topic name")
         (:name "id" :type number :description "Entry id")
         (:name "limit" :type number :description "Most entries")
         (:name "around" :type number :description "Neighbours each side")
         (:name "kinds" :type string :description "Comma-separated entry kinds")
         (:name "tape" :type string :description "Timeline name for conversation")))

(superchat-tool-define
 "tape_query" :class 'read :function #'superchat-recall--query :deferred t
 :description
 (concat "Run a read-only SELECT on the Tape; rows come back as JSON arrays, one per line, "
         "at most 200. Table: entry(id INTEGER PRIMARY KEY, tape TEXT, kind TEXT, "
         "text TEXT, data TEXT (JSON), refs TEXT (JSON array of ids), scope TEXT, at REAL). "
         "kind is user, assistant, tool, anchor, note, timer, inbox or event; entry_fts indexes text.")
 :args '((:name "sql" :type string :description "A SELECT statement" :required t)))

(superchat-tool-define
 "note" :class 'read :function #'superchat-recall--note
 :description "Keep a conclusion worth remembering, with evidence ids in sources (citing a note in sources never replaces it). Pass replaces to supersede same-scope notes, and retire=true to retire them without keeping a new note."
 :args '((:name "title" :type string :description "Short title (required unless retire is true)")
         (:name "text" :type string :description "The conclusion or reason" :required t)
         (:name "sources" :type string :description "Comma-separated evidence entry ids")
         (:name "replaces" :type string :description "Comma-separated same-scope note ids to supersede or retire")
         (:name "retire" :type boolean :description "True to retire replaces without staying active")))

(provide 'superchat-recall)
;;; superchat-recall.el ends here
