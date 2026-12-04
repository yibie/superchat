;;; superchat-view.el --- Named functions from arguments to entries -*- lexical-binding: t; -*-

;;; Commentary:
;; Context for the model is always built from a view; nothing is carried over
;; implicitly.  Views only read the Tape.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'superchat)
(require 'superchat-tape)

(defvar superchat-view--registry nil
  "Alist of (NAME FUNCTION . DOC), in definition order.")

(defun superchat-view-define (name function doc)
  "Define view NAME, a symbol.  FUNCTION takes a plist and returns entries."
  (setq superchat-view--registry
        (append (assq-delete-all name superchat-view--registry)
                (list (cons name (cons function doc))))))

(defun superchat-view-remove (name)
  "Remove view NAME."
  (setq superchat-view--registry (assq-delete-all name superchat-view--registry)))

(defun superchat-view (name &rest args)
  "The entries of view NAME for the plist ARGS."
  (funcall (or (cadr (assq name superchat-view--registry))
               (error "Unknown view: %s" name))
           args))

(defun superchat-view-names ()
  "Alist of (NAME . DOC) of every view."
  (mapcar (lambda (v) (cons (car v) (cddr v))) superchat-view--registry))

(defun superchat-view-clip (text max)
  "TEXT cut to at most MAX characters, ending in a mark that says how many
were cut; TEXT itself when it fits."
  (if (<= (length text) max)
      text
    (let ((keep (max 0 (- max (length (format "... [%d characters cut]" (length text)))))))
      (format "%s... [%d characters cut]" (substring text 0 keep) (- (length text) keep)))))

(defun superchat-view--cut (entry &optional single)
  "The text of ENTRY; cut a tool result to 400 characters unless SINGLE."
  (let ((text (plist-get entry :text)))
    (if (and (not single) (eq (plist-get entry :kind) 'tool))
        (superchat-view-clip text 400)
      text)))

(defun superchat-view--header (entry multi)
  "Header line of ENTRY; adds `:tape' when MULTI and `:title' on notes."
  (let ((title (and (eq (plist-get entry :kind) 'note)
                    (plist-get (plist-get entry :data) :title))))
    (concat (format "#%d %s %s" (plist-get entry :id) (plist-get entry :kind)
                    (format-time-string "%F %R" (plist-get entry :at)))
            (and multi (format "  %s" (plist-get entry :tape)))
            (and (stringp title) (not (string-empty-p title)) (format "  %s" title)))))

(defun superchat-view--omitted (n &optional keep-order)
  "The line that says N entries were dropped, or nothing."
  (if (> n 0)
      (if keep-order (format "\n\n[%d lower-ranked entries left out]" n)
        (format "[%d earlier entries left out]\n\n" n))
    ""))

(defun superchat-view--block (block)
  "BLOCK, (ID HEADER . TEXT), as text: no newline after a header with no text."
  (if (string-empty-p (cddr block)) (cadr block) (concat (cadr block) "\n" (cddr block))))

(defun superchat-view-render (entries &optional max-chars keep-order)
  "ENTRIES as text, in the order given.  Over MAX-CHARS the entries with
the smallest ids are dropped (or from the end when KEEP-ORDER is non-nil)
and counted; a single block still over it has its text cut, with a mark
saying so, or left out when not even the mark fits.  The header line of a
block is never cut: it is what the text is cited by."
  (let* ((multi (> (length (delete-dups (mapcar (lambda (e) (plist-get e :tape)) entries))) 1))
         (single (null (cdr entries)))
         (blocks (mapcar (lambda (e)
                           (cons (plist-get e :id)
                                 (cons (superchat-view--header e multi)
                                       (superchat-view--cut e single))))
                         entries))
         (drop-order (if keep-order (reverse (mapcar #'car blocks))
                       (sort (mapcar #'car blocks) #'<)))
         (total (- (cl-loop for b in blocks sum (+ 2 (length (superchat-view--block b)))) 2))
         (dropped 0)
         (over (lambda () (and max-chars (> (+ total (length (superchat-view--omitted dropped keep-order)))
                                            max-chars)))))
    (while (and (cdr blocks) (funcall over))
      (let ((block (assq (pop drop-order) blocks)))
        (cl-decf total (+ 2 (length (superchat-view--block block))))
        (setq blocks (delq block blocks))
        (cl-incf dropped)))
    (when (funcall over)
      (let* ((block (car blocks))
             (room (- max-chars (length (superchat-view--omitted dropped keep-order))
                      (length (cadr block)) 1))
             (text (superchat-view-clip (cddr block) (max 0 room))))
        (setcdr (cdr block) (if (> (length text) room) "" text))))
    (let ((body (mapconcat #'superchat-view--block blocks "\n\n"))
          (note (superchat-view--omitted dropped keep-order)))
      (if keep-order (concat body note) (concat note body)))))

(defun superchat-view--in-order (entries)
  "ENTRIES without duplicates, in id order."
  (sort (cl-remove-duplicates entries :key (lambda (e) (plist-get e :id)))
        (lambda (a b) (< (plist-get a :id) (plist-get b :id)))))

(defun superchat-view--conversation (args)
  "The timeline of :tape from its latest anchor; see the view `conversation'."
  (let* ((tape (or (plist-get args :tape) (error "The view conversation needs :tape")))
         (anchor (car (superchat-tape-entries :tape tape :kinds '(anchor)
                                              :newest t :limit 1)))
         (rows (superchat-tape-entries
                :tape tape :after (and anchor (1- (plist-get anchor :id))))))
    ;; An anchor with no text stands for the entries it refers to: a fork.
    (if (and anchor (plist-get anchor :refs) (string-empty-p (plist-get anchor :text)))
        (append (delq nil (mapcar #'superchat-tape-get
                                  (sort (copy-sequence (plist-get anchor :refs)) #'<)))
                rows)
      rows)))

(defun superchat-view--topic (args)
  "The entries from each anchor named :name to the next anchor of its timeline."
  (let ((scope (plist-get args :scope)))
    (cl-loop
     for (id next) in
     (superchat-tape-select
      (concat "SELECT a.id, (SELECT MIN(b.id) FROM entry b WHERE b.tape = a.tape"
              " AND b.kind = 'anchor' AND b.id > a.id) FROM entry a"
              " WHERE a.kind = 'anchor' AND json_extract(a.data, '$.name') = ?"
              (if scope " AND a.scope = ?" "") " ORDER BY a.id")
      (append (list (plist-get args :name)) (and scope (list scope))))
     append (superchat-tape-entries :tape (plist-get (superchat-tape-get id) :tape)
                                    :after (1- id) :before next))))

(defun superchat-view--search (args)
  "Hits of :query with :around neighbours each side, best hit first."
  (let ((around (or (plist-get args :around) 1))
        (query (plist-get args :query))
        (seen (make-hash-table :test 'eql))
        out)
    (when (or (null query) (string-empty-p query))
      (error "The view search needs a :query"))
    (dolist (hit (superchat-tape-search query :scope (plist-get args :scope)
                                        :kinds (plist-get args :kinds)
                                        :limit (or (plist-get args :limit) 8)))
      (let* ((id (plist-get hit :id))
             (tape (plist-get hit :tape))
             (group (if (> around 0)
                        (append (superchat-tape-entries :tape tape :before id :limit around :newest t)
                                (list hit)
                                (superchat-tape-entries :tape tape :after id :limit around))
                      (list hit))))
        (dolist (e group)
          (unless (gethash (plist-get e :id) seen)
            (puthash (plist-get e :id) t seen)
            (push e out)))))
    (nreverse out)))

(defun superchat-view--notes (args)
  "Notes, newest first; with :scope, that scope and \"home\".  A note with
`:retire t', or named in `:replaces' of a later same-scope note, is left out."
  (let* ((scope (plist-get args :scope))
         (query (plist-get args :query))
         (limit (or (plist-get args :limit) 20))
         (replaced (superchat-tape-select
                    (concat "SELECT n.scope, r.value, n.id FROM entry n,"
                            " json_each(n.data, '$.replaces') r"
                            " WHERE n.kind = 'note'")))
         (found (cl-loop
                 for s in (if scope (delete-dups (list scope "home")) '(nil))
                 append (if query
                            (superchat-tape-search query :scope s :kinds '(note))
                          (superchat-tape-entries :scope s :kinds '(note) :newest t)))))
    (take limit
          (seq-remove
           (lambda (e)
             (let ((id (plist-get e :id)) (sc (plist-get e :scope)))
               (or (plist-get (plist-get e :data) :retire)
                   (cl-some (lambda (row)
                              (and (equal (nth 0 row) sc) (eql (nth 1 row) id)
                                   (> (nth 2 row) id)))
                            replaced))))
           (nreverse (superchat-view--in-order found))))))

(defun superchat-view--timelines (args)
  "Per timeline, newest first: its latest anchor, else its first user entry."
  (let ((scope (plist-get args :scope)))
    (mapcar (lambda (row) (superchat-tape-get (car row)))
            (superchat-tape-select
             (concat "SELECT COALESCE("
                     "(SELECT MAX(id) FROM entry WHERE tape = e.tape AND kind = 'anchor'),"
                     "(SELECT MIN(id) FROM entry WHERE tape = e.tape AND kind = 'user'))"
                     " FROM entry e WHERE tape IN (SELECT tape FROM entry"
                     " WHERE kind IN ('anchor', 'user')) AND tape NOT IN "
                     "(SELECT tape FROM entry WHERE kind = 'user'"
                     " AND json_extract(data, '$.ephemeral') = 1)"
                     (if scope " AND scope = ?" "")
                     " GROUP BY tape ORDER BY MAX(id) DESC LIMIT ?")
             (append (and scope (list scope))
                     (list (or (plist-get args :limit) 30)))))))

(defun superchat-view--sources (args)
  "The entries named by the refs of entry :id."
  (when-let* ((entry (superchat-tape-get (plist-get args :id))))
    (superchat-view--in-order
     (delq nil (mapcar #'superchat-tape-get (plist-get entry :refs))))))

(defun superchat-view--trace (args)
  "Entry :id with the entries it rests on and those resting on it, in id order."
  (when-let* ((trace (superchat-tape-trace (plist-get args :id))))
    (superchat-view--in-order
     (delq nil (mapcar #'superchat-tape-get
                       (append (plist-get trace :sources) (list (plist-get args :id))
                               (plist-get trace :derived)))))))

(defun superchat-view--window (args)
  "Entry :id with up to :around (default 3) neighbours each side in its timeline."
  (let ((id (or (plist-get args :id) (error "The view window needs :id")))
        (around (or (plist-get args :around) 3)))
    (when-let* ((entry (superchat-tape-get id)))
      (let ((tape (plist-get entry :tape)))
        (if (> around 0)
            (append (superchat-tape-entries :tape tape :before id :limit around :newest t)
                    (list entry)
                    (superchat-tape-entries :tape tape :after id :limit around))
          (list entry))))))

(defun superchat-view--call-code (tool)
  "The code of the `eval_elisp' call that `tool' entry TOOL answers, or nil."
  (let ((id (plist-get (plist-get tool :data) :call-id)))
    (cl-loop for e in (superchat-tape-entries :tape (plist-get tool :tape) :kinds '(assistant)
                                              :before (plist-get tool :id) :newest t :limit 5)
             thereis (cl-loop for call in (plist-get (plist-get e :data) :calls)
                              when (equal (plist-get call :id) id)
                              return (plist-get (plist-get call :args) :code)))))

(defun superchat-view--recipes (args)
  "Results of `eval_elisp' an answer rests on, whose code names :name; newest
first, each code once, its code added to its data as :code."
  (let ((name (regexp-quote (plist-get args :name))) codes out)
    (dolist (answer (superchat-tape-entries :scope (plist-get args :scope)
                                            :kinds '(assistant) :newest t
                                            :limit (or (plist-get args :limit) 400)))
      (dolist (id (plist-get answer :refs))
        (let* ((tool (superchat-tape-get id))
               (data (plist-get tool :data))
               (code (and (equal (plist-get data :name) "eval_elisp")
                          (not (plist-get data :error))
                          (superchat-view--call-code tool))))
          (when (and code (string-match-p name code) (not (member code codes)))
            (push code codes)
            (push (plist-put (copy-sequence tool) :data (append data (list :code code))) out)))))
    (nreverse out)))

(superchat-view-define
 'conversation #'superchat-view--conversation
 ":tape. The timeline from its latest anchor to its end; all of it with no anchor.")
(superchat-view-define
 'topic #'superchat-view--topic
 ":name, :scope optional. Entries from each anchor of that name to the next anchor.")
(superchat-view-define
 'search #'superchat-view--search
 ":query, :scope, :kinds, :limit (8), :around (1). Hits with neighbours, in id order.")
(superchat-view-define
 'notes #'superchat-view--notes
 ":scope optional, :query optional, :limit (20). Notes, newest first.")
(superchat-view-define
 'timelines #'superchat-view--timelines
 ":scope optional, :limit (30). Per timeline, latest anchor else first user entry.")
(superchat-view-define
 'sources #'superchat-view--sources
 ":id. The entries that entry ID refers to.")
(superchat-view-define
 'trace #'superchat-view--trace
 ":id. Entry ID, the entries it rests on and the later ones resting on it.")
(superchat-view-define
 'window #'superchat-view--window
 ":id, :around (3). Entry ID with AROUND neighbours each side in its timeline.")
(superchat-view-define
 'recipes #'superchat-view--recipes
 ":name, :scope optional, :limit (400 answers). Cited eval_elisp results whose code names NAME.")

(provide 'superchat-view)
;;; superchat-view.el ends here
