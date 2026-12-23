;;; org-clockify-sync.el --- Reviewed two-way sync for org-clockify  -*- lexical-binding: t; -*-

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; `org-clockify-sync' compares Org CLOCK lines with Clockify time entries and
;; shows what a sync would change.  Nothing is written until you press x, and
;; then only the ticked rows are.
;;
;; The work is split in five:
;;   scan     Org files -> clock records        (no requests)
;;   fetch    Clockify  -> entry records        (few requests, all counted)
;;   analyze  records + last synced state -> rows   (pure, no I/O)
;;   review   rows -> the *Clockify Sync* buffer
;;   apply    ticked rows -> operations -> Org files, then Clockify
;;
;; An Org clock record is a plist:
;;   :id :start :end :name :key :file :pos :line :heading-pos :olp
;;   :project-id :task-id
;; A Clockify entry record is a plist:
;;   :id :start :end :name :key :project-id :task-id :tag-ids :billable
;; Times are Unix seconds; :end is nil while a clock is running.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-clock)
(require 'org-clockify)

(defcustom org-clockify-sync-tolerance 60
  "Differences of up to this many seconds count as the same time.
Org stores minutes and Clockify stores seconds, so some slack is needed."
  :type 'integer
  :group 'org-clockify)

(defconst org-clockify-sync--page-size 200
  "Time entries to request per page.")

(defconst org-clockify-sync--bulk-size 50
  "Time entries to change per bulk update request.")

(defconst org-clockify-sync--max-lookups 5
  "Most single-entry lookups, and most task lists, fetched per preview.")

(define-error 'org-clockify-api-error "Clockify request failed")
(define-error 'org-clockify-quota-error "Clockify hourly request limit reached")

;;;; Names and times

(defun org-clockify-sync--normalize (name)
  "Return NAME reduced to a form suitable for comparison."
  (let ((text (org-link-display-format (or name ""))))
    (setq text (replace-regexp-in-string "\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\]" " " text))
    (setq text (replace-regexp-in-string "[ \t\n\u00a0]+" " " text))
    (downcase (string-trim text))))

(defun org-clockify-sync--time= (a b)
  "Return non-nil if times A and B are equal within the tolerance.
Both are first rounded down to the minute, the precision Org has."
  (and a b
       (<= (* 60 (abs (- (floor a 60) (floor b 60))))
           org-clockify-sync-tolerance)))

(defun org-clockify-sync--zero-p (record)
  "Return non-nil if RECORD is finished but lasted less than a minute."
  (and (plist-get record :end)
       (< (- (plist-get record :end) (plist-get record :start)) 60)))

(defun org-clockify-sync--in-range-p (record from to)
  "Return non-nil if RECORD starts between FROM and TO."
  (and (>= (plist-get record :start) from)
       (< (plist-get record :start) to)))

(defun org-clockify-sync--similarity (a b)
  "Return how alike the normalized names A and B are, from 0 to 1."
  (if (or (string-empty-p a) (string-empty-p b))
      0.0
    (let* ((words-a (delete-dups (split-string a "[^[:alnum:]]+" t)))
           (words-b (delete-dups (split-string b "[^[:alnum:]]+" t)))
           (shared (length (seq-intersection words-a words-b)))
           (total (length (seq-union words-a words-b)))
           (longest (max (length a) (length b))))
      (max (if (zerop total) 0.0 (/ (float shared) total))
           (- 1.0 (/ (float (string-distance a b)) longest))))))

;;;; Scanning Org

(defconst org-clockify-sync--clock-re
  "^[ \t]*CLOCK:[ \t]*\\(\\[[^]\n]+\\]\\)\\(?:--\\(\\[[^]\n]+\\]\\)\\)?"
  "Matches a CLOCK line; groups 1 and 2 are the start and end timestamps.")

(defun org-clockify-sync--heading-id (record)
  "Return a string identifying the heading that RECORD belongs to."
  (concat (plist-get record :file) "\0"
          (mapconcat #'identity (plist-get record :olp) "\0")))

(defun org-clockify-sync--sync-files ()
  "Return the existing files to sync, without duplicates."
  (delete-dups
   (mapcar #'file-truename
           (seq-filter #'file-readable-p (org-clockify--sync-files)))))

(defun org-clockify-sync--scan-buffer (file)
  "Scan the current Org buffer, which visits FILE.
Return a plist (:clocks RECORDS :headings RECORDS)."
  (let (clocks headings)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let ((case-fold-search nil)
              (re "^\\(?:\\*+ \\|[ \t]*CLOCK:\\)")
              heading)
          (while (re-search-forward re nil t)
            (beginning-of-line)
            (cond
             ((looking-at-p org-outline-regexp-bol)
              (let ((name (substring-no-properties (or (org-get-heading t t t t) ""))))
                (setq heading
                      (list :name name
                            :key (org-clockify-sync--normalize name)
                            :file file
                            :heading-pos (point)
                            :olp (mapcar #'substring-no-properties
                                         (org-get-outline-path t))
                            :project-id (org-clockify-get-project-id)
                            :task-id (org-clockify-get-task-id)))
                (push heading headings)))
             ((and heading
                   (looking-at org-clockify-sync--clock-re)
                   (not (save-match-data (org-in-block-p '("src" "example")))))
              (let* ((start (match-string-no-properties 1))
                     (end (match-string-no-properties 2))
                     (line (buffer-substring-no-properties
                            (line-beginning-position) (line-end-position))))
                (push (append
                       (list :id (org-clockify--parse-clock-entry-id line)
                             :start (floor (org-time-string-to-seconds start))
                             :end (and end (floor (org-time-string-to-seconds end)))
                             :pos (point)
                             :line line)
                       heading)
                      clocks))))
            (forward-line 1)))))
    (list :clocks (nreverse clocks) :headings (nreverse headings))))

(defun org-clockify-sync--visit (file)
  "Return a buffer visiting FILE without asking anything.
A buffer without unsaved edits is first brought up to date with the disk."
  (let ((buffer (find-file-noselect file t)))
    (with-current-buffer buffer
      (when (and (not (verify-visited-file-modtime)) (not (buffer-modified-p)))
        (revert-buffer t t t)))
    buffer))

(defun org-clockify-sync--scan (files)
  "Scan the Org FILES.  Return a plist (:clocks RECORDS :headings RECORDS)."
  (let (clocks headings)
    (dolist (file files)
      (with-current-buffer (org-clockify-sync--visit file)
        (when (derived-mode-p 'org-mode)
          (let ((found (org-clockify-sync--scan-buffer file)))
            (setq clocks (nconc clocks (plist-get found :clocks))
                  headings (nconc headings (plist-get found :headings)))))))
    (list :clocks clocks :headings headings)))

(defun org-clockify-sync--ids-elsewhere (files)
  "Return a hash of Clockify IDs recorded in Org files other than FILES.
Looks at every Org and Org archive file next to FILES, so that archived
or unlisted entries are not mistaken for missing ones."
  (let ((ids (make-hash-table :test 'equal))
        (dirs (delete-dups (mapcar #'file-name-directory files))))
    (dolist (dir dirs)
      (dolist (file (directory-files dir t "\\.org\\(?:_archive\\)?\\'"))
        (when (and (file-regular-p file)
                   (file-readable-p file)
                   (not (member (file-truename file) files)))
          (with-temp-buffer
            (insert-file-contents file)
            (while (re-search-forward "^[ \t]*clockify:\\([[:alnum:]]+\\)" nil t)
              (puthash (match-string 1) file ids))))))
    ids))

;;;; Reading from Clockify

(defvar org-clockify-sync-api-function #'org-clockify-sync--api
  "Function called with ENDPOINT and PARAMS to GET data from Clockify.
Tests replace it.")

(defun org-clockify-sync--api (endpoint &optional params)
  "GET ENDPOINT with PARAMS from Clockify and return the parsed data.
Signal `org-clockify-quota-error' rather than use the reserved requests,
and `org-clockify-api-error' (with the HTTP status) on any failure, so that
a failed request is never mistaken for an empty answer."
  (org-clockify-sync--check-quota)
  (let* ((response (org-clockify--make-get-request endpoint params nil #'ignore))
         (status (request-response-status-code response)))
    (cond
     ((eql status 429)
      (signal 'org-clockify-quota-error (list "Clockify answered 429")))
     ((or (null status) (not (<= 200 status 299))
          (request-response-error-thrown response))
      (signal 'org-clockify-api-error (list status endpoint)))
     (t (request-response-data response)))))

(defun org-clockify-sync--get (endpoint &optional params)
  "GET ENDPOINT with PARAMS through `org-clockify-sync-api-function'."
  (funcall org-clockify-sync-api-function endpoint params))

(defun org-clockify-sync--parse-entry (data)
  "Turn the Clockify time entry DATA into an entry record."
  (let ((interval (alist-get 'timeInterval data))
        (name (or (alist-get 'description data) "")))
    (list :id (alist-get 'id data)
          :start (org-clockify--parse-utc-time (alist-get 'start interval))
          :end (org-clockify--parse-utc-time (alist-get 'end interval))
          :name name
          :key (org-clockify-sync--normalize name)
          :project-id (alist-get 'projectId data)
          :task-id (alist-get 'taskId data)
          :tag-ids (append (alist-get 'tagIds data) nil)
          :billable (eq (alist-get 'billable data) t)
          :type (alist-get 'type data)
          :custom-fields
          (mapcar (lambda (field)
                    `(("customFieldId" . ,(alist-get 'customFieldId field))
                      ("value" . ,(alist-get 'value field))))
                  (alist-get 'customFieldValues data)))))

(defun org-clockify-sync--fetch-entries (from to)
  "Fetch every regular Clockify entry that starts between FROM and TO."
  (let ((page 1) entries more)
    (while
        (let ((data (org-clockify-sync--get
                     (format "workspaces/%s/user/%s/time-entries"
                             org-clockify-workspace-id org-clockify-user-id)
                     `(("start" . ,(org-clockify--format-time from))
                       ("end" . ,(org-clockify--format-time to))
                       ("page" . ,(number-to-string page))
                       ("page-size" . ,(number-to-string
                                        org-clockify-sync--page-size))))))
          (seq-doseq (item data)
            ;; Breaks and time off have their own types; leave them alone.
            (when (member (alist-get 'type item) '(nil "REGULAR"))
              (push (org-clockify-sync--parse-entry item) entries)))
          (setq more (>= (length data) org-clockify-sync--page-size)
                page (1+ page))
          more))
    (nreverse entries)))

(defun org-clockify-sync--lookup (id)
  "Look up the single Clockify entry ID.
Return its record, or the symbol `missing' if Clockify does not have it."
  (condition-case err
      (org-clockify-sync--parse-entry
       (org-clockify-sync--get
        (format "workspaces/%s/time-entries/%s" org-clockify-workspace-id id)))
    (org-clockify-api-error
     (if (memq (nth 1 err) '(400 404))
         'missing
       (signal (car err) (cdr err))))))

(defun org-clockify-sync--tasks (project-id)
  "Return the tasks of PROJECT-ID as (:id :name) plists, cached on disk."
  (let* ((name (concat "tasks-" project-id))
         (cached (org-clockify--cache-get name)))
    (if cached
        (car cached)
      (org-clockify--cache-put
       name
       (mapcar (lambda (task)
                 (list :id (alist-get 'id task) :name (alist-get 'name task)))
               (org-clockify-sync--get
                (format "workspaces/%s/projects/%s/tasks"
                        org-clockify-workspace-id project-id)
                '(("page-size" . "999"))))))))

;;;; Matching

(defun org-clockify-sync--link-p (org remote)
  "Return non-nil if ORG and REMOTE are plainly the same entry."
  (and (string= (plist-get org :key) (plist-get remote :key))
       (org-clockify-sync--time= (plist-get org :start) (plist-get remote :start))
       (org-clockify-sync--time= (plist-get org :end) (plist-get remote :end))))

(defun org-clockify-sync--maybe-same-p (org remote)
  "Return non-nil if ORG and REMOTE could be the same entry.
Either the times agree but the names do not, or the names agree and the
times overlap.  A REMOTE that is still running overlaps from its start on."
  (let ((start-a (plist-get org :start)) (end-a (plist-get org :end))
        (start-b (plist-get remote :start)) (end-b (plist-get remote :end)))
    (or (and (org-clockify-sync--time= start-a start-b)
             (org-clockify-sync--time= end-a end-b))
        (and (string= (plist-get org :key) (plist-get remote :key))
             (< start-a (or end-b most-positive-fixnum))
             (< start-b end-a)))))

(defun org-clockify-sync--match (orgs remotes)
  "Match ORGS, which have no Clockify ID, with unclaimed REMOTES.
Return a plist:
  :pairs    list of (ORG . REMOTE), each side used once
  :unclear  list of (ORG . REMOTES) that need a person to decide
  :orgs :remotes  the records left over."
  (let (pairs unclear)
    ;; Certain matches: one candidate, seen from both sides.
    (dolist (org orgs)
      (let ((candidates (seq-filter (lambda (r) (org-clockify-sync--link-p org r))
                                    remotes)))
        (when (and (= 1 (length candidates))
                   (= 1 (seq-count (lambda (o)
                                     (org-clockify-sync--link-p o (car candidates)))
                                   orgs)))
          (push (cons org (car candidates)) pairs))))
    (setq orgs (seq-remove (lambda (o) (assq o pairs)) orgs)
          remotes (seq-remove (lambda (r) (rassq r pairs)) remotes))
    ;; Possible matches.
    (dolist (org orgs)
      (let ((candidates (seq-filter
                         (lambda (r) (org-clockify-sync--maybe-same-p org r))
                         remotes)))
        (when candidates (push (cons org candidates) unclear))))
    (let ((claimed (apply #'append (mapcar #'cdr unclear))))
      (list :pairs (nreverse pairs)
            :unclear (nreverse unclear)
            :orgs (seq-remove (lambda (o) (assq o unclear)) orgs)
            :remotes (seq-remove (lambda (r) (memq r claimed)) remotes)))))

(defun org-clockify-sync--find-headings (key headings)
  "Find HEADINGS for the normalized name KEY.
Return (exact . LIST) or (similar . LIST), best first; LIST may be nil."
  (let ((exact (and (not (string-empty-p key))
                    (seq-filter (lambda (h) (string= key (plist-get h :key)))
                                headings))))
    (if exact
        (cons 'exact exact)
      (let (scored)
        (dolist (heading headings)
          (let ((score (org-clockify-sync--similarity key (plist-get heading :key))))
            (when (>= score 0.5) (push (cons score heading) scored))))
        (cons 'similar
              (seq-take (mapcar #'cdr (sort scored (lambda (a b) (> (car a) (car b)))))
                        3))))))

;;;; Merging

(defun org-clockify-sync--merge (org remote base same-p)
  "Compare the values ORG and REMOTE with BASE, the last synced value.
SAME-P compares two values.  BASE is a list (VALUE), or nil if unknown.
Return `same', `push' (only Org changed), `pull' (only Clockify changed)
or `conflict'."
  (cond ((funcall same-p org remote) 'same)
        ((null base) 'conflict)
        ((funcall same-p org (car base)) 'pull)
        ((funcall same-p remote (car base)) 'push)
        (t 'conflict)))

(defun org-clockify-sync--merge-names (org remote base)
  "Merge the names of ORG and REMOTE given the state BASE.
A clock may have been put under a heading with another name on purpose;
BASE then has that name as :org-name, and the difference is not a change."
  (let* ((org (plist-get org :key))
         (remote (plist-get remote :key))
         (old-remote (and base (org-clockify-sync--normalize (plist-get base :name))))
         (old-org (if (plist-get base :org-name)
                      (org-clockify-sync--normalize (plist-get base :org-name))
                    old-remote)))
    (cond ((string= org remote) 'same)
          ((null (plist-get base :name)) 'conflict)
          ((and (string= org old-org) (string= remote old-remote)) 'same)
          ((string= org old-org) 'pull)
          ((string= remote old-remote) 'push)
          (t 'conflict))))

(defun org-clockify-sync--merge-times (org remote base)
  "Merge the start and end of ORG and REMOTE given the state BASE.
Edits to different ends on different sides count as a conflict."
  (let* ((results (mapcar
                   (lambda (field)
                     (org-clockify-sync--merge
                      (plist-get org field) (plist-get remote field)
                      (and base (list (plist-get base field)))
                      #'org-clockify-sync--time=))
                   '(:start :end)))
         (changed (delete-dups (remq 'same results))))
    (cond ((null changed) 'same)
          ((cdr changed) 'conflict)
          (t (car changed)))))

;;;; Projects

(defun org-clockify-sync--real-project (project-id context)
  "Return PROJECT-ID, or nil if it is missing or the default project.
CONTEXT is as for `org-clockify-sync--analyze'."
  (and project-id
       (not (string-empty-p project-id))
       (not (equal project-id (plist-get context :default-project)))
       project-id))

(defun org-clockify-sync--org-project (org context)
  "Return the project chosen for ORG in the review, or set in the file."
  (or (cdr (assoc (org-clockify-sync--heading-id org)
                  (plist-get context :project-choices)))
      (org-clockify-sync--real-project (plist-get org :project-id) context)))

(defun org-clockify-sync--unanimous (ids)
  "Return the single value that all the non-nil IDS share, else nil."
  (let ((distinct (delete-dups (delq nil (copy-sequence ids)))))
    (and distinct (null (cdr distinct)) (car distinct))))

(defun org-clockify-sync--suggest-project (org linked orgs remotes state context)
  "Suggest a project for the heading of ORG.
LINKED are the Clockify entries already matched to that heading.  ORGS,
REMOTES and STATE are searched for the same name and for sibling headings.
Return (PROJECT-ID . REASON) or nil."
  (let* ((key (plist-get org :key))
         (usable (lambda (id)
                   (let ((id (org-clockify-sync--real-project id context)))
                     (and id (member id (plist-get context :active-projects)) id))))
         (linked-ids (delete-dups
                      (delq nil (mapcar (lambda (r) (funcall usable (plist-get r :project-id)))
                                        linked))))
         found)
    (cond
     ;; Its own entries disagree: do not guess.
     ((cdr linked-ids) nil)
     (linked-ids (cons (car linked-ids) "already set in Clockify"))
     ((setq found
            (org-clockify-sync--unanimous
             (append
              (mapcar (lambda (r) (and (string= key (plist-get r :key))
                                       (funcall usable (plist-get r :project-id))))
                      (append remotes orgs))
              (mapcar (lambda (item)
                        (and (string= key (org-clockify-sync--normalize
                                           (plist-get (cdr item) :name)))
                             (funcall usable (plist-get (cdr item) :project-id))))
                      state))))
      (cons found "same name used before"))
     ((setq found
            (let ((parent (butlast (plist-get org :olp))))
              (and parent
                   (org-clockify-sync--unanimous
                    (mapcar (lambda (o)
                              (and (equal (plist-get o :file) (plist-get org :file))
                                   (equal parent (butlast (plist-get o :olp)))
                                   (funcall usable (plist-get o :project-id))))
                            (plist-get context :headings))))))
      (cons found "used by headings beside it")))))

(defun org-clockify-sync--task-for (org project-id context)
  "Return the Clockify task ID that ORG should have within PROJECT-ID.
Only tasks known to exist in that project are returned."
  (let ((tasks (cdr (assoc project-id (plist-get context :tasks)))))
    (or (car (seq-filter (lambda (id) (equal id (plist-get org :task-id)))
                         (mapcar (lambda (task) (plist-get task :id)) tasks)))
        (org-clockify-sync--unanimous
         (mapcar (lambda (task)
                   (and (string= (plist-get org :key)
                                 (org-clockify-sync--normalize (plist-get task :name)))
                        (plist-get task :id)))
                 tasks)))))

;;;; Analysis

(defun org-clockify-sync--row (section kind &rest props)
  "Make a review row of KIND in SECTION with PROPS."
  (let* ((org (plist-get props :org))
         (remote (plist-get props :remote)))
    (append (list :section section :kind kind
                  :key (format "%s|%s|%s" kind
                               (or (plist-get remote :id) (plist-get org :id) "")
                               (if org
                                   (format "%s@%s" (plist-get org :file)
                                           (or (plist-get org :pos)
                                               (plist-get org :heading-pos)))
                                 "")))
            props)))

(defun org-clockify-sync--analyze-pair (org remote base context)
  "Return the rows needed to bring ORG and REMOTE together.
BASE is their last synced state, or nil."
  (let ((times (org-clockify-sync--merge-times org remote base))
        (name (org-clockify-sync--merge-names org remote base))
        (org-project (org-clockify-sync--org-project org context))
        (remote-project (org-clockify-sync--real-project
                         (plist-get remote :project-id) context))
        push rows)
    ;; Times.
    (pcase times
      ('push (push :times push))
      ('pull (push (org-clockify-sync--row 'safe 'pull-times :org org :remote remote)
                   rows))
      ('conflict
       (push (org-clockify-sync--row
              'choice 'conflict-times :org org :remote remote
              :choices '((push . "Use the Org times")
                         (pull . "Use the Clockify times")))
             rows)))
    ;; Name.  A heading is never renamed from Clockify without asking.
    (pcase name
      ('push (push :name push))
      ((or 'pull 'conflict)
       (push (org-clockify-sync--row
              'choice 'conflict-name :org org :remote remote
              :choices '((push . "Use the Org heading in Clockify")
                         (move . "Move this clock to another heading")))
             rows)))
    ;; Project.  With none in Org, the heading is listed under "Projects".
    (when (and org-project (not (equal org-project remote-project)))
      (let ((chosen (assoc (org-clockify-sync--heading-id org)
                           (plist-get context :project-choices))))
        (if (or chosen
                (and (null remote-project)
                     (not (equal org-project (plist-get base :project-id))))
                (and remote-project base
                     (equal remote-project (plist-get base :project-id))))
            (push :project push)
          (push (org-clockify-sync--row
                 'choice 'conflict-project :org org :remote remote
                 :choices '((push . "Use the Org project in Clockify")
                            (pull . "Use the Clockify project in Org")))
                rows))))
    ;; Task: follows the project that the entry will end up with.
    (let ((task (and org-project
                     (or (memq :project push) (equal org-project remote-project))
                     (org-clockify-sync--task-for org org-project context))))
      (when (and task (not (equal task (plist-get remote :task-id))))
        (push :task push)))
    (when push
      (push (org-clockify-sync--row 'safe 'push :org org :remote remote
                                    :fields (nreverse push))
            rows))
    (nreverse rows)))

(defun org-clockify-sync--analyze-unmatched (remote context)
  "Return the row for REMOTE, which no Org clock corresponds to."
  (if (assoc (plist-get remote :id) (plist-get context :state))
      (org-clockify-sync--row
       'choice 'deleted-org :remote remote
       :choices '((restore . "Put it back in Org")
                  (delete . "Delete it from Clockify too")))
    (let* ((alias (cdr (assoc (plist-get remote :key) (plist-get context :aliases))))
           (headings (plist-get context :headings))
           (remembered (and alias
                            (seq-filter
                             (lambda (h) (equal alias (org-clockify-sync--heading-id h)))
                             headings)))
           (found (if remembered
                      (cons 'exact remembered)
                    (org-clockify-sync--find-headings (plist-get remote :key) headings))))
      (if (and (eq (car found) 'exact) (null (cddr found)))
          (org-clockify-sync--row 'safe 'pull-new :remote remote :org (cadr found))
        (org-clockify-sync--row
         'choice 'no-heading :remote remote :headings (cdr found)
         :ambiguous (eq (car found) 'exact)
         :choices
         (append (mapcar (lambda (h)
                           (cons h (format "Add to %s"
                                           (org-clockify-sync--describe-heading h))))
                         (cdr found))
                 '((pick . "Pick another heading")
                   (create . "Create a new heading"))))))))

(defun org-clockify-sync--analyze (orgs remotes context)
  "Work out how ORGS and REMOTES differ, without changing anything.
CONTEXT is a plist:
  :from :to          the range being synced
  :state             alist of ID to last synced (:start :end :name :project-id)
  :headings          every Org heading record
  :elsewhere         hash of IDs recorded in Org files that are not synced
  :lookups           alist of ID to entry record or `missing'
  :default-project   ID that stands for \"no project\"
  :active-projects   IDs that may be suggested
  :project-choices   alist of heading ID to project ID, chosen in the review
  :tasks             alist of project ID to tasks
  :aliases           alist of normalized name to heading ID
Return a plist (:rows ROWS :pairs PAIRS :ignored ALIST :in-sync COUNT)."
  (let* ((from (plist-get context :from))
         (to (plist-get context :to))
         (state (plist-get context :state))
         (elsewhere (or (plist-get context :elsewhere)
                        (make-hash-table :test 'equal)))
         (inside (lambda (r) (org-clockify-sync--in-range-p r from to)))
         (by-id (make-hash-table :test 'equal))
         (remote-by-id (make-hash-table :test 'equal))
         (zero 0) (running 0) (archived 0) (unverified 0) (in-sync 0)
         pairs loose free rows)
    (dolist (remote remotes)
      (puthash (plist-get remote :id) remote remote-by-id))
    ;; Split the Org clocks.
    (dolist (org orgs)
      (let ((id (plist-get org :id)))
        (cond
         ((null (plist-get org :end))
          (when (funcall inside org) (cl-incf running)))
         (id (puthash id (cons org (gethash id by-id)) by-id))
         ((org-clockify-sync--zero-p org)
          (when (funcall inside org) (cl-incf zero)))
         ;; One day of slack, like the fetch, so that range edges still match.
         ((org-clockify-sync--in-range-p org (- from 86400) (+ to 86400))
          (push org loose)))))
    (setq loose (nreverse loose))
    ;; Clocks that already carry an ID.
    (maphash
     (lambda (id clocks)
       (let* ((org (car clocks))
              (lookup (cdr (assoc id (plist-get context :lookups))))
              (remote (or (gethash id remote-by-id)
                          (and (consp lookup) lookup)))
              (relevant (or (seq-some inside clocks)
                            (and remote (funcall inside remote)))))
         (cond
          ((not relevant))
          ((cdr clocks)
           (push (org-clockify-sync--row
                  'choice 'duplicate-id :org org :remote remote
                  :clocks (reverse clocks)
                  :choices '((visit . "Fix it by hand in Org")))
                 rows))
          ((and remote (null (plist-get remote :end)))
           (push (org-clockify-sync--row
                  'choice 'still-running :org org :remote remote
                  :choices '((push . "Stop it in Clockify at the Org end time")))
                 rows))
          ((and (org-clockify-sync--zero-p org)
                (or (null remote) (org-clockify-sync--zero-p remote)))
           (cl-incf zero))
          (remote (push (cons org remote) pairs))
          ((eq lookup 'missing)
           (push (org-clockify-sync--row
                  'choice 'deleted-remote :org org
                  :choices '((restore . "Create it again in Clockify")
                             (delete . "Delete the clock from Org too")))
                 rows))
          (t (cl-incf unverified)))))
     by-id)
    ;; Clockify entries that no ID points to.
    (dolist (remote remotes)
      (let ((id (plist-get remote :id)))
        (cond
         ((gethash id by-id))
         ((gethash id elsewhere)
          (when (funcall inside remote) (cl-incf archived)))
         ((and (plist-get remote :end) (org-clockify-sync--zero-p remote))
          (when (funcall inside remote) (cl-incf zero)))
         (t (push remote free)))))
    (let ((match (org-clockify-sync--match loose (nreverse free))))
      (dolist (pair (plist-get match :pairs))
        (when (or (funcall inside (car pair)) (funcall inside (cdr pair)))
          (push (org-clockify-sync--row 'safe 'link :org (car pair) :remote (cdr pair))
                rows)
          (push pair pairs)))
      (dolist (item (plist-get match :unclear))
        (when (or (funcall inside (car item)) (seq-some inside (cdr item)))
          (push (org-clockify-sync--row
                 'choice 'maybe-same :org (car item) :remotes (cdr item)
                 :choices
                 (append (mapcar (lambda (r)
                                   (cons r (format "Same as Clockify \"%s\" %s"
                                                   (plist-get r :name)
                                                   (org-clockify-sync--describe-times r))))
                                 (cdr item))
                         '((separate . "Different work: keep both"))))
                rows)))
      (dolist (org (plist-get match :orgs))
        (when (funcall inside org)
          (push (org-clockify-sync--row
                 'safe 'push-new :org org
                 :project-id (org-clockify-sync--org-project org context))
                rows)))
      (dolist (remote (plist-get match :remotes))
        (when (funcall inside remote)
          (if (null (plist-get remote :end))
              (cl-incf running)
            (push (org-clockify-sync--analyze-unmatched remote context) rows)))))
    ;; Differences within each pair.
    (dolist (pair pairs)
      (let ((found (org-clockify-sync--analyze-pair
                    (car pair) (cdr pair)
                    (cdr (assoc (plist-get (cdr pair) :id) state))
                    context)))
        (if found
            (setq rows (append found rows))
          (cl-incf in-sync))))
    ;; Headings without a project, once each.
    (let (groups)
      (dolist (org (append (mapcar #'car pairs)
                           (delq nil (mapcar (lambda (row)
                                               (and (memq (plist-get row :kind)
                                                          '(push-new pull-new))
                                                    (plist-get row :org)))
                                             rows))))
        (unless (org-clockify-sync--real-project (plist-get org :project-id) context)
          (cl-pushnew org (alist-get (org-clockify-sync--heading-id org)
                                     groups nil nil #'equal))))
      (dolist (group groups)
        (let* ((clocks (cdr group))
               (org (car clocks))
               (linked (delq nil (mapcar (lambda (o) (cdr (assq o pairs))) clocks)))
               (choice (cdr (assoc (car group) (plist-get context :project-choices))))
               (suggestion (org-clockify-sync--suggest-project
                            org linked orgs remotes state context)))
          (push (org-clockify-sync--row
                 'project 'set-project :org org :count (length clocks)
                 :project-id (or choice (car suggestion))
                 :chosen (and choice t)
                 :reason (if choice "chosen by you" (cdr suggestion)))
                rows))))
    (list :rows (sort rows #'org-clockify-sync--row<)
          :pairs pairs
          :in-sync in-sync
          :ignored (seq-filter
                    (lambda (item) (> (cdr item) 0))
                    (list (cons "zero-minute" zero)
                          (cons "still running" running)
                          (cons "in other Org files" archived)
                          (cons "not checked in Clockify" unverified))))))

(defun org-clockify-sync--row-time (row)
  "Return the start time that ROW is about."
  (or (plist-get (plist-get row :org) :start)
      (plist-get (plist-get row :remote) :start)
      0))

(defun org-clockify-sync--row< (a b)
  "Return non-nil if row A should be listed before row B."
  (let ((time-a (org-clockify-sync--row-time a))
        (time-b (org-clockify-sync--row-time b)))
    (if (= time-a time-b)
        (string< (plist-get a :key) (plist-get b :key))
      (< time-a time-b))))

(defun org-clockify-sync--unresolved-ids (orgs remotes from to)
  "Return the IDs of ORGS between FROM and TO that REMOTES do not contain."
  (let ((known (make-hash-table :test 'equal)))
    (dolist (remote remotes) (puthash (plist-get remote :id) t known))
    (delete-dups
     (delq nil
           (mapcar (lambda (org)
                     (let ((id (plist-get org :id)))
                       (and id (plist-get org :end)
                            (not (gethash id known))
                            (not (org-clockify-sync--zero-p org))
                            (org-clockify-sync--in-range-p org from to)
                            id)))
                   orgs)))))

;;;; From reviewed rows to operations
;;
;; An operation is a plist that can be printed and read back, so that work
;; left over when the hourly limit is reached survives a restart.  :type is
;;   project  set the Clockify project properties of :org's heading
;;   times    give the Org clock the times of :remote
;;   insert   add :remote as a clock under :heading, or a new heading :title
;;   link     record the ID of :remote below the Org clock
;;   move     move the Org clock to :heading
;;   remove   delete the Org clock
;;   edit     send the :fields of the Org clock to Clockify
;;   create   create the Org clock in Clockify
;;   delete   delete :remote from Clockify
;; The first six change Org; the last three each need requests.

(defconst org-clockify-sync--remote-types '(edit delete create)
  "Types of operation that change Clockify, in the order they are sent.")

(defun org-clockify-sync--remote-op-p (op)
  "Return non-nil if OP changes Clockify rather than Org."
  (memq (plist-get op :type) org-clockify-sync--remote-types))

(defun org-clockify-sync--row-ops (row choice context)
  "Return the operations that carry out ROW.
CHOICE is (OPTION DATA) for rows that need one.  CONTEXT is as for
`org-clockify-sync--analyze'."
  (let* ((org (plist-get row :org))
         (remote (plist-get row :remote))
         (option (car choice))
         (data (cadr choice))
         (project (and org (org-clockify-sync--org-project org context)))
         (task (and project (org-clockify-sync--task-for org project context)))
         (edit (lambda (fields)
                 (list (list :type 'edit :org org :remote remote :fields fields
                             :project-id project :task-id task))))
         (create (lambda ()
                   (list (list :type 'create :org org
                               :project-id (or project (plist-get context :default-project))
                               :task-id task)))))
    (pcase (plist-get row :kind)
      ('set-project (list (list :type 'project :org org
                                :project-id (plist-get row :project-id))))
      ('push (funcall edit (plist-get row :fields)))
      ('push-new (funcall create))
      ('pull-times (list (list :type 'times :org org :remote remote)))
      ('pull-new (list (list :type 'insert :heading org :remote remote)))
      ('link (list (list :type 'link :org org :remote remote)))
      ('conflict-times
       (pcase option
         ('push (funcall edit '(:times)))
         ('pull (list (list :type 'times :org org :remote remote)))))
      ('conflict-name
       (pcase option
         ('push (funcall edit '(:name)))
         ('move (list (list :type 'move :org org :remote remote :heading data)))))
      ('conflict-project
       (pcase option
         ('push (funcall edit '(:project)))
         ('pull (list (list :type 'project :org org
                            :project-id (plist-get remote :project-id))))))
      ('maybe-same
       (cond ((eq option 'separate) (funcall create))
             ((consp option) (list (list :type 'link :org org :remote option)))))
      ('no-heading
       (cond ((eq option 'create)
              (list (list :type 'insert :remote remote :file (car data)
                          :title (cdr data) :remember t)))
             (option
              (list (list :type 'insert :remote remote :remember t
                          :heading (if (eq option 'pick) data option))))))
      ('deleted-org
       (pcase option
         ('restore (list (list :type 'insert :remote remote :heading data)))
         ('delete (list (list :type 'delete :remote remote)))))
      ('deleted-remote
       (pcase option
         ('restore (funcall create))
         ('delete (list (list :type 'remove :org org)))))
      ('still-running (and (eq option 'push) (funcall edit '(:times)))))))

(defun org-clockify-sync--combine-edits (ops)
  "Merge the edits in OPS that concern the same Clockify entry."
  (let (result)
    (dolist (op ops)
      (let ((same (and (eq 'edit (plist-get op :type))
                       (seq-find (lambda (other)
                                   (and (eq 'edit (plist-get other :type))
                                        (equal (plist-get (plist-get op :remote) :id)
                                               (plist-get (plist-get other :remote) :id))))
                                 result))))
        (if same
            (plist-put same :fields (seq-union (plist-get same :fields)
                                               (plist-get op :fields)))
          (push (copy-sequence op) result))))
    (nreverse result)))

(defun org-clockify-sync--ops (rows ticked-p choice-of context)
  "Return the operations for the ROWS that satisfy TICKED-P.
CHOICE-OF returns the choice made for a row.  CONTEXT is as usual."
  (let* ((ticked (seq-filter ticked-p rows))
         ;; Without its link, a pair is two unrelated entries: do not edit it.
         (unlinked (delq nil
                         (mapcar (lambda (row)
                                   (and (eq 'link (plist-get row :kind))
                                        (not (memq row ticked))
                                        (plist-get (plist-get row :remote) :id)))
                                 rows))))
    (org-clockify-sync--combine-edits
     (apply #'append
            (mapcar
             (lambda (row)
               (unless (member (plist-get (plist-get row :remote) :id) unlinked)
                 (org-clockify-sync--row-ops row (funcall choice-of row) context)))
             ticked)))))

(defun org-clockify-sync--cost (ops)
  "Return how many requests OPS need, including reading Clockify again."
  (if (null ops) 0
    (let ((count (lambda (type)
                   (seq-count (lambda (op) (eq type (plist-get op :type))) ops))))
      (+ 1 (funcall count 'create) (funcall count 'delete)
         (ceiling (funcall count 'edit) org-clockify-sync--bulk-size)))))

(defun org-clockify-sync--option-side (kind option)
  "Return `org' or `clockify', the side that OPTION of a KIND row changes.
Return `both' if it suits a sync in either direction."
  (pcase (list kind option)
    (`(,(or 'set-project 'link 'duplicate-id) ,_) 'both)
    (`(,(or 'push 'push-new 'still-running) ,_) 'clockify)
    (`(,(or 'pull-times 'pull-new 'no-heading) ,_) 'org)
    (`(maybe-same ,(pred consp)) 'both)
    ('(maybe-same separate) 'clockify)
    (`(deleted-org ,o) (if (eq o 'restore) 'org 'clockify))
    (`(deleted-remote ,o) (if (eq o 'restore) 'clockify 'org))
    (`(,_ push) 'clockify)
    (_ 'org)))

(defun org-clockify-sync--restrict (rows direction filter)
  "Keep the parts of ROWS that suit DIRECTION and satisfy FILTER.
DIRECTION is `org', `clockify' or nil for both.  FILTER may be nil."
  (let (result)
    (dolist (row rows)
      (let* ((kind (plist-get row :kind))
             (fits (lambda (option)
                     (or (null direction)
                         (memq (org-clockify-sync--option-side kind option)
                               (list 'both direction)))))
             (choices (plist-get row :choices))
             (kept (seq-filter (lambda (c) (funcall fits (car c))) choices)))
        (when (and (or (null filter) (funcall filter row))
                   (if choices kept (funcall fits nil)))
          (push (if choices (plist-put (copy-sequence row) :choices kept) row)
                result))))
    (nreverse result)))

;;;; Changing Org files

(defvar org-clockify-sync--state nil
  "Alist of Clockify ID to last synced values, while a sync is applied.")

(defvar org-clockify-sync--aliases nil
  "Alist of normalized name to heading ID, while a sync is applied.")

(defvar org-clockify-sync--backup-directory nil
  "Where the sync being applied keeps its backups, or nil before the first.")

(defvar org-clockify-sync--backed-up nil
  "Files already backed up by the sync being applied.")

(defconst org-clockify-sync--backups-kept 20
  "Number of backup directories to keep.")

(defun org-clockify-sync--save-state ()
  "Write the sync state to disk."
  (org-clockify--write-data "state.eld"
                            (list :entries org-clockify-sync--state
                                  :aliases org-clockify-sync--aliases)))

(defun org-clockify-sync--remember (id &rest values)
  "Record that both sides now agree on VALUES, a plist, for entry ID."
  (let ((entry (copy-sequence (cdr (assoc id org-clockify-sync--state)))))
    (while values
      (setq entry (plist-put entry (pop values) (pop values))))
    (setf (alist-get id org-clockify-sync--state nil nil #'equal) entry)))

(defun org-clockify-sync--forget (id)
  "Drop entry ID from the sync state."
  (setq org-clockify-sync--state
        (assoc-delete-all id org-clockify-sync--state)))

(defun org-clockify-sync--remember-agreement (org remote context)
  "Record the values on which ORG and REMOTE already agree."
  (let ((id (plist-get remote :id)))
    (dolist (field '(:start :end))
      (when (org-clockify-sync--time= (plist-get org field) (plist-get remote field))
        (org-clockify-sync--remember id field (plist-get org field))))
    (when (string= (plist-get org :key) (plist-get remote :key))
      (org-clockify-sync--remember id :name (plist-get org :name)
                                   :org-name (plist-get org :name)))
    (when (equal (org-clockify-sync--real-project (plist-get org :project-id) context)
                 (org-clockify-sync--real-project (plist-get remote :project-id) context))
      (org-clockify-sync--remember id :project-id
                                   (org-clockify-sync--real-project
                                    (plist-get remote :project-id) context)))))

(defun org-clockify-sync--backup ()
  "Copy the current Org buffer to this sync's backup directory, once."
  (unless (member buffer-file-name org-clockify-sync--backed-up)
    (unless org-clockify-sync--backup-directory
      (let ((root (org-clockify--data-file "backups/")))
        (make-directory root t)
        ;; Names are dates, so the oldest sort first.
        (dolist (old (butlast (directory-files root t "\\`[0-9]\\{8\\}-[0-9]\\{6\\}")
                              (1- org-clockify-sync--backups-kept)))
          (delete-directory old t))
        (setq org-clockify-sync--backup-directory
              (file-name-as-directory
               (make-temp-file (expand-file-name
                                (format-time-string "%Y%m%d-%H%M%S-") root)
                               t)))))
    (let ((name (replace-regexp-in-string "/" "!" buffer-file-name t t)))
      (save-restriction
        (widen)
        (let ((coding-system-for-write 'utf-8-unix))
          (write-region nil nil
                        (expand-file-name name org-clockify-sync--backup-directory)
                        nil 'silent))))
    (push buffer-file-name org-clockify-sync--backed-up)))

(defun org-clockify-sync--file-problem (file)
  "Return why FILE cannot be changed safely, or nil if it can."
  (cond
   ((not (file-writable-p file)) "the file is not writable")
   (t
    (with-current-buffer (org-clockify-sync--visit file)
      (cond ((not (verify-visited-file-modtime))
             "the file changed on disk while its buffer has unsaved edits")
            (buffer-read-only "its buffer is read-only"))))))

(defun org-clockify-sync--only (items preferred-p)
  "Return the one of ITEMS that satisfies PREFERRED-P, or the only item."
  (or (seq-find preferred-p items)
      (and (null (cdr items)) (car items))))

(defun org-clockify-sync--locate (record scan)
  "Return a marker at RECORD, a clock or heading, using SCAN of its file.
Return nil unless it is still exactly as it was when reviewed."
  (let* ((line (plist-get record :line))
         (place (if line :pos :heading-pos))
         (found (org-clockify-sync--only
                 (seq-filter
                  (lambda (item)
                    (and (equal (plist-get item :olp) (plist-get record :olp))
                         (or (null line)
                             (and (equal line (plist-get item :line))
                                  (equal (plist-get item :id) (plist-get record :id))))))
                  (plist-get scan (if line :clocks :headings)))
                 (lambda (item) (equal (plist-get item place)
                                       (plist-get record place))))))
    (when found
      (with-current-buffer (find-buffer-visiting (plist-get record :file))
        ;; Text inserted at the marker goes before it.
        (copy-marker (plist-get found place) t)))))

(defmacro org-clockify-sync--at (marker &rest body)
  "Run BODY at MARKER in its buffer, widened, after making a backup."
  (declare (indent 1))
  `(with-current-buffer (marker-buffer ,marker)
     (org-clockify-sync--backup)
     (save-excursion
       (save-restriction
         (widen)
         (goto-char ,marker)
         ,@body))))

(defun org-clockify-sync--clock-text (start end)
  "Return the text of a CLOCK line from START to END."
  (let ((minutes (- (floor end 60) (floor start 60)))
        (format "[%Y-%m-%d %a %H:%M]"))
    (format "CLOCK: %s--%s => %2d:%02d"
            (format-time-string format start) (format-time-string format end)
            (/ minutes 60) (% minutes 60))))

(defun org-clockify-sync--write-times (marker start end)
  "Give the CLOCK line at MARKER the times START and END."
  (org-clockify-sync--at marker
    (when (looking-at "[ \t]*\\(CLOCK:.*\\)$")
      (replace-match (org-clockify-sync--clock-text start end) t t nil 1))))

(defun org-clockify-sync--write-id (marker id)
  "Record the Clockify ID below the CLOCK line at MARKER.
An ID that is already there is replaced."
  (org-clockify-sync--at marker
    (end-of-line)
    (if (looking-at "\n[ \t]*clockify:\\([[:alnum:]]+\\)")
        (replace-match id t t nil 1)
      (insert "\n  clockify:" id))))

(defun org-clockify-sync--delete-clock (marker)
  "Delete the CLOCK line at MARKER together with its ID line."
  (org-clockify-sync--at marker
    (when (looking-at "[ \t]*CLOCK:.*\n?\\(?:[ \t]*clockify:[[:alnum:]]+[ \t]*\\(?:\n\\|\\'\\)\\)?")
      (replace-match "" t t))))

(defun org-clockify-sync--insert-clock (marker remote)
  "Add REMOTE as a clock under the heading at MARKER.
Follow the user's `org-clock-into-drawer' setting."
  (org-clockify-sync--at marker
    (let ((drawer (org-clock-drawer-name)))
      (save-excursion
        (goto-char (point-max))
        (unless (bolp) (insert "\n")))
      (let ((end (save-excursion (outline-next-heading) (point))))
        (if (and drawer
                 (re-search-forward (format "^[ \t]*:%s:[ \t]*$" (regexp-quote drawer))
                                    end t))
            (forward-line 1)
          (org-end-of-meta-data)
          (when drawer
            (insert ":" drawer ":\n:END:\n")
            (forward-line -1))))
      (insert (org-clockify-sync--clock-text (plist-get remote :start)
                                             (plist-get remote :end))
              "\n  clockify:" (plist-get remote :id) "\n"))))

(defun org-clockify-sync--write-project (marker project-id)
  "Set the properties for PROJECT-ID on the heading of the text at MARKER."
  (let ((project (seq-find (lambda (p) (equal project-id (plist-get p :id)))
                           org-clockify-projects)))
    (unless project (error "Unknown Clockify project"))
    (org-clockify-sync--at marker
      (org-back-to-heading t)
      (if (plist-get project :client)
          (org-entry-put nil "org-clockify-project-client" (plist-get project :client))
        (org-entry-delete nil "org-clockify-project-client"))
      (org-entry-put nil "org-clockify-project-name" (plist-get project :name))
      (org-entry-put nil "org-clockify-project-id" project-id))))

(defun org-clockify-sync--new-heading (file title)
  "Add a top-level heading TITLE at the end of FILE and return its marker."
  (with-current-buffer (find-file-noselect file t)
    (org-clockify-sync--backup)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (let ((start (point)))
          (insert "* " title "\n")
          (copy-marker start t))))))

(defun org-clockify-sync--save (buffer)
  "Save BUFFER if it has changes, without asking anything."
  (with-current-buffer buffer
    (when (buffer-modified-p)
      (unless (verify-visited-file-modtime)
        (error "%s changed on disk; its buffer is not saved" (buffer-name)))
      (let ((save-silently t)) (save-buffer)))))

(defun org-clockify-sync--apply-to-org (op created context)
  "Carry out OP, which changes Org.
CREATED is a hash of headings made during this sync.  CONTEXT is as usual."
  (let* ((marker (plist-get op :marker))
         (target (plist-get op :target))
         (org (plist-get op :org))
         (remote (plist-get op :remote))
         (id (plist-get remote :id)))
    (pcase (plist-get op :type)
      ('project (org-clockify-sync--write-project marker (plist-get op :project-id)))
      ('times
       (org-clockify-sync--write-times marker (plist-get remote :start)
                                       (plist-get remote :end))
       (org-clockify-sync--remember id :start (plist-get remote :start)
                                    :end (plist-get remote :end)))
      ('link
       (org-clockify-sync--write-id marker id)
       (org-clockify-sync--remember-agreement org remote context))
      ('move
       ;; The old clock goes first, so a failure cannot leave two.
       (org-clockify-sync--delete-clock marker)
       (org-clockify-sync--insert-clock
        target (append (list :id id) org))
       (org-clockify-sync--remember id :name (plist-get remote :name)
                                    :org-name (plist-get (plist-get op :heading) :name)))
      ('remove
       (org-clockify-sync--delete-clock marker)
       (org-clockify-sync--forget (plist-get org :id)))
      ('insert
       (unless target
         (let ((key (cons (plist-get op :file) (plist-get op :title))))
           (setq target (or (gethash key created)
                            (puthash key (org-clockify-sync--new-heading
                                          (car key) (cdr key))
                                     created)))))
       (org-clockify-sync--insert-clock target remote)
       (org-clockify-sync--remember id :start (plist-get remote :start)
                                    :end (plist-get remote :end)
                                    :name (plist-get remote :name)
                                    :org-name (or (plist-get op :title)
                                                  (plist-get (plist-get op :heading)
                                                             :name)))
       (when (plist-get op :remember)
         (setf (alist-get (plist-get remote :key) org-clockify-sync--aliases
                          nil nil #'equal)
               (org-clockify-sync--heading-id
                (or (plist-get op :heading)
                    (list :file (plist-get op :file)
                          :olp (list (plist-get op :title)))))))))
    (when-let* ((place (or target marker)))
      (org-clockify-sync--save (marker-buffer place)))
    (when (and marker target (not (eq (marker-buffer marker) (marker-buffer target))))
      (org-clockify-sync--save (marker-buffer marker)))))

;;;; Changing Clockify

(defvar org-clockify-sync-write-function #'org-clockify-sync--write
  "Function called with METHOD, ENDPOINT and DATA to change Clockify.
It returns (STATUS . RESPONSE-DATA); STATUS is nil if no answer came.
Tests replace it.")

(defun org-clockify-sync--check-quota ()
  "Signal `org-clockify-quota-error' if a sync may not send a request now."
  (let ((available (org-clockify--requests-available)))
    (when (and available (<= available 0))
      (signal 'org-clockify-quota-error
              (list (format "%d of %d requests used in the last hour"
                            (length (org-clockify--recent-requests))
                            org-clockify-requests-per-hour))))))

(defun org-clockify-sync--write (method endpoint data)
  "Send DATA to ENDPOINT of Clockify with METHOD, one of `POST' `PUT' `DELETE'.
Return (STATUS . RESPONSE-DATA)."
  (org-clockify-sync--check-quota)
  (let* ((json (and data (json-encode data)))
         (response
          (pcase method
            ('POST (org-clockify--make-post-request endpoint json nil #'ignore nil t))
            ('PUT (org-clockify--make-put-request endpoint json nil #'ignore nil t))
            ('DELETE (org-clockify--make-delete-request endpoint nil #'ignore))))
         (status (request-response-status-code response)))
    (when (eql status 429)
      (signal 'org-clockify-quota-error (list "Clockify answered 429")))
    (cons status (request-response-data response))))

(defun org-clockify-sync--payload (op)
  "Return the full Clockify entry that the edit OP should result in.
Every field is sent, changed or not, because Clockify does not document
what happens to fields that are left out."
  (let* ((org (plist-get op :org))
         (remote (plist-get op :remote))
         (fields (plist-get op :fields))
         (time (lambda (field)
                 ;; Keep Clockify's exact seconds for an end that is unchanged.
                 (if (and (memq :times fields)
                          (not (org-clockify-sync--time= (plist-get org field)
                                                         (plist-get remote field))))
                     (plist-get org field)
                   (plist-get remote field))))
         (end (funcall time :end)))
    `(("id" . ,(plist-get remote :id))
      ("start" . ,(org-clockify--format-time (funcall time :start)))
      ("end" . ,(and end (org-clockify--format-time end)))
      ("description" . ,(plist-get (if (memq :name fields) org remote) :name))
      ("projectId" . ,(if (memq :project fields) (plist-get op :project-id)
                        (plist-get remote :project-id)))
      ;; A task belongs to one project, so it cannot follow the entry.
      ("taskId" . ,(if (or (memq :project fields) (memq :task fields))
                       (plist-get op :task-id)
                     (plist-get remote :task-id)))
      ("tagIds" . ,(vconcat (plist-get remote :tag-ids)))
      ("billable" . ,(if (plist-get remote :billable) t :json-false))
      ,@(and (plist-get remote :type) `(("type" . ,(plist-get remote :type))))
      ,@(and (plist-get remote :custom-fields)
             `(("customFields" . ,(vconcat (plist-get remote :custom-fields))))))))

(defun org-clockify-sync--payload-mismatch (payload record)
  "Return the names of the fields of RECORD that differ from PAYLOAD."
  (let ((get (lambda (name) (cdr (assoc name payload)))))
    (delq nil
          (list
           (unless (equal (org-clockify--parse-utc-time (funcall get "start"))
                          (plist-get record :start))
             "start")
           (unless (equal (org-clockify--parse-utc-time (funcall get "end"))
                          (plist-get record :end))
             "end")
           (unless (equal (org-clockify-sync--normalize (funcall get "description"))
                          (plist-get record :key))
             "name")
           (unless (equal (funcall get "projectId") (plist-get record :project-id))
             "project")
           (unless (equal (funcall get "taskId") (plist-get record :task-id)) "task")
           (unless (equal (sort (append (funcall get "tagIds") nil) #'string<)
                          (sort (copy-sequence (plist-get record :tag-ids)) #'string<))
             "tags")
           (unless (eq (eq t (funcall get "billable"))
                       (and (plist-get record :billable) t))
             "billable")))))

(defun org-clockify-sync--response-records (data)
  "Return the entry records in DATA, one JSON object or an array of them."
  (cond ((vectorp data) (mapcar #'org-clockify-sync--parse-entry data))
        ((and (consp data) (assq 'id data))
         (list (org-clockify-sync--parse-entry data)))))

(defun org-clockify-sync--finish-edit (op records context)
  "Check the edit OP against RECORDS, the entries Clockify sent back.
Record the new state and return nil, or return a description of a problem."
  (let* ((id (plist-get (plist-get op :remote) :id))
         (payload (org-clockify-sync--payload op))
         (record (seq-find (lambda (r) (equal id (plist-get r :id))) records))
         (wrong (and record (org-clockify-sync--payload-mismatch payload record)))
         (name (plist-get (plist-get op :org) :name)))
    (cond
     ((null record)
      (format "%s: Clockify did not confirm the edit; the next sync will check it" name))
     (wrong
      (format "%s: Clockify kept a different %s" name (string-join wrong ", ")))
     (t
      (dolist (field (plist-get op :fields))
        (pcase field
          (:times (org-clockify-sync--remember id :start (plist-get record :start)
                                               :end (plist-get record :end)))
          (:name (org-clockify-sync--remember id :name (plist-get record :name)
                                               :org-name (plist-get record :name)))
          (:project (org-clockify-sync--remember
                     id :project-id (org-clockify-sync--real-project
                                     (plist-get record :project-id) context)))))
      nil))))

(defun org-clockify-sync--create-payload (op)
  "Return the new Clockify entry for the create OP."
  (let ((org (plist-get op :org)))
    (org-clockify-sync--at (plist-get op :marker)
      (let ((tags (org-clockify--resolve-tag-ids)))
        `(("start" . ,(org-clockify--format-time (plist-get org :start)))
          ("end" . ,(org-clockify--format-time (plist-get org :end)))
          ("description" . ,(plist-get org :name))
          ("projectId" . ,(plist-get op :project-id))
          ,@(and (plist-get op :task-id) `(("taskId" . ,(plist-get op :task-id))))
          ,@(and tags `(("tagIds" . ,(vconcat tags))))
          ,@(and (org-clockify-get-billable) '(("billable" . t))))))))

;;;; Applying

(defconst org-clockify-sync--compared-fields
  '(:start :end :name :project-id :task-id :tag-ids :billable)
  "Fields that must be unchanged in Clockify since the review.")

(defun org-clockify-sync--op-name (op)
  "Return the name of the entry that OP is about."
  (let ((name (or (plist-get (plist-get op :org) :name)
                  (plist-get (plist-get op :remote) :name)
                  "")))
    (if (string-empty-p name) "(no description)" name)))

(defun org-clockify-sync--check-remote (op fresh)
  "Return why OP no longer fits Clockify, or nil if it does.
FRESH is a hash of ID to the entries as they are now."
  (when-let* ((remote (plist-get op :remote))
              (id (plist-get remote :id)))
    (let ((now (or (gethash id fresh)
                   (puthash id (org-clockify-sync--lookup id) fresh))))
      (cond ((eq now 'missing)
             (unless (eq 'delete (plist-get op :type)) "it is no longer in Clockify"))
            ((seq-some (lambda (field)
                         (not (equal (plist-get now field) (plist-get remote field))))
                       org-clockify-sync--compared-fields)
             "it changed in Clockify after you reviewed it")))))

(defun org-clockify-sync--prepare (ops fresh)
  "Check OPS against the Org files and FRESH before anything is written.
Return (READY . PROBLEMS); each ready operation has its markers set."
  (let ((scans (make-hash-table :test 'equal))
        ready problems)
    (cl-flet ((scan (file)
                (or (gethash file scans)
                    (puthash file
                             (let ((problem (org-clockify-sync--file-problem file)))
                               (if problem (list :problem problem)
                                 (org-clockify-sync--scan (list file))))
                             scans))))
      (dolist (op ops)
        (let* ((op (copy-sequence op))
               (org (plist-get op :org))
               (heading (plist-get op :heading))
               (files (delq nil (list (plist-get org :file) (plist-get heading :file)
                                      (plist-get op :file))))
               (problem
                (or (seq-some (lambda (file) (plist-get (scan file) :problem)) files)
                    (org-clockify-sync--check-remote op fresh)
                    (and org
                         (null (plist-get
                                (setq op (plist-put op :marker
                                                    (org-clockify-sync--locate
                                                     org (scan (plist-get org :file)))))
                                :marker))
                         "it changed in Org after you reviewed it")
                    (and heading
                         (null (plist-get
                                (setq op (plist-put op :target
                                                    (org-clockify-sync--locate
                                                     (org-clockify-sync--as-heading heading)
                                                     (scan (plist-get heading :file)))))
                                :target))
                         "the heading to add it to has moved"))))
          (if problem
              (push (format "%s: skipped, %s" (org-clockify-sync--op-name op) problem)
                    problems)
            (push op ready)))))
    (cons (nreverse ready) (nreverse problems))))

(defun org-clockify-sync--as-heading (record)
  "Return RECORD without the parts that describe a clock line."
  (list :file (plist-get record :file) :olp (plist-get record :olp)
        :heading-pos (plist-get record :heading-pos)))

(defun org-clockify-sync--still-there-p (op)
  "Return non-nil if the clock of OP is still at its marker."
  (let ((marker (plist-get op :marker)) (org (plist-get op :org)))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (save-restriction
          (widen)
          (goto-char marker)
          (let ((line (buffer-substring-no-properties (line-beginning-position)
                                                      (line-end-position))))
            (and (bolp)
                 (equal line (plist-get org :line))
                 (equal (org-clockify--parse-clock-entry-id line)
                        (plist-get org :id)))))))))

(defun org-clockify-sync--clean-op (op)
  "Return OP without its markers, ready to be stored on disk."
  (let (clean)
    (while op
      (let ((key (pop op)) (value (pop op)))
        (unless (memq key '(:marker :target))
          (setq clean (nconc clean (list key value))))))
    clean))

(defun org-clockify-sync--save-queue (ops from known)
  "Keep OPS, from a sync that began at FROM, for later.
KNOWN is a hash of the Clockify IDs that belong to other entries.
With no OPS, remove the queue."
  (if ops
      (org-clockify--write-data
       "queue.eld" (list :workspace org-clockify-workspace-id
                         :from from
                         :known (hash-table-keys known)
                         :ops (mapcar #'org-clockify-sync--clean-op ops)))
    (let ((file (org-clockify--data-file "queue.eld")))
      (when (file-exists-p file) (delete-file file)))))

(defun org-clockify-sync--existing-copies (org fresh known)
  "Return the entries in FRESH that already are ORG but were not in KNOWN.
They come from an earlier attempt whose answer never arrived."
  (let (found)
    (maphash (lambda (id remote)
               (when (and (consp remote)
                          (not (gethash id known))
                          (plist-get remote :end)
                          (org-clockify-sync--link-p org remote))
                 (push remote found)))
             fresh)
    found))

(defun org-clockify-sync--send (ops fresh known from context)
  "Carry out OPS, which change Clockify, saving what is left at every step.
FRESH is a hash of the current entries and KNOWN of the IDs that belong to
something else.  FROM is the start of the range.  Return a plist
\(:done COUNT :left OPS :stopped REASON :problems LIST)."
  (let ((done 0) (single nil) problems stopped
        (left (sort (copy-sequence ops)
                    (lambda (a b)
                      (< (seq-position org-clockify-sync--remote-types
                                       (plist-get a :type))
                         (seq-position org-clockify-sync--remote-types
                                       (plist-get b :type)))))))
    (cl-flet ((finish (batch)
                (setq left (seq-remove (lambda (op) (memq op batch)) left))
                (org-clockify-sync--save-state)
                (org-clockify-sync--save-queue left from known))
              (problem (op text)
                (push (format "%s: %s" (org-clockify-sync--op-name op) text) problems))
              (ok-p (status) (and status (<= 200 status 299))))
      (org-clockify-sync--save-queue left from known)
      (condition-case err
          (while (and left (not stopped))
            (let* ((op (car left)) (type (plist-get op :type)))
              (pcase type
                ('edit
                 (let* ((batch (seq-take
                                (seq-take-while
                                 (lambda (o) (eq 'edit (plist-get o :type))) left)
                                (if single 1 org-clockify-sync--bulk-size)))
                        (payloads (mapcar #'org-clockify-sync--payload batch))
                        (answer
                         (if single
                             (funcall org-clockify-sync-write-function 'PUT
                                      (format "workspaces/%s/time-entries/%s"
                                              org-clockify-workspace-id
                                              (cdr (assoc "id" (car payloads))))
                                      (cdr (car payloads)))
                           (funcall org-clockify-sync-write-function 'PUT
                                    (format "workspaces/%s/user/%s/time-entries"
                                            org-clockify-workspace-id
                                            org-clockify-user-id)
                                    (vconcat payloads)))))
                   (cond
                    ((ok-p (car answer))
                     (let ((records (org-clockify-sync--response-records (cdr answer))))
                       (dolist (o batch)
                         (let ((trouble (org-clockify-sync--finish-edit o records context)))
                           (if trouble (push trouble problems) (cl-incf done))))
                       (finish batch)))
                    ;; No answer, or a server error: an edit is safe to repeat.
                    ((or (null (car answer)) (>= (car answer) 500))
                     (setq stopped "Clockify could not be reached"))
                    ;; Refused as a group: find the culprit one by one.
                    ((not single) (setq single t))
                    (t (problem op (format "Clockify refused the edit (HTTP %s)"
                                           (car answer)))
                       (finish batch)))))
                ('delete
                 (let* ((id (plist-get (plist-get op :remote) :id))
                        (status (if (eq 'missing (gethash id fresh)) 404
                                  (car (funcall org-clockify-sync-write-function 'DELETE
                                                (format "workspaces/%s/time-entries/%s"
                                                        org-clockify-workspace-id id)
                                                nil)))))
                   (cond ((or (ok-p status) (eql status 404))
                          (org-clockify-sync--forget id)
                          (cl-incf done) (finish (list op)))
                         ((or (null status) (>= status 500))
                          (setq stopped "Clockify could not be reached"))
                         (t (problem op (format "Clockify refused to delete it (HTTP %s)"
                                                status))
                            (finish (list op))))))
                ('create
                 (let* ((org (plist-get op :org))
                        (file (plist-get org :file))
                        (copies (org-clockify-sync--existing-copies org fresh known))
                        (trouble (or (org-clockify-sync--file-problem file)
                                     (and (not (org-clockify-sync--still-there-p op))
                                          "it changed in Org during the sync"))))
                   (cond
                    (trouble (problem op (concat "skipped, " trouble))
                             (finish (list op)))
                    ((cdr copies)
                     (problem op "skipped, Clockify already has several like it")
                     (finish (list op)))
                    (copies
                     (org-clockify-sync--finish-create op (car copies) known context)
                     (cl-incf done) (finish (list op)))
                    (t
                     (let* ((answer (funcall org-clockify-sync-write-function 'POST
                                             (format "workspaces/%s/time-entries"
                                                     org-clockify-workspace-id)
                                             (org-clockify-sync--create-payload op)))
                            (record (and (ok-p (car answer))
                                         (car (org-clockify-sync--response-records
                                               (cdr answer))))))
                       (cond
                        (record
                         (org-clockify-sync--finish-create op record known context)
                         (cl-incf done) (finish (list op)))
                        ;; It may have been created: never send it twice.
                        ((or (null (car answer)) (ok-p (car answer))
                             (>= (car answer) 500))
                         (problem op "no clear answer from Clockify; the next sync will check whether it was created")
                         (finish (list op))
                         (setq stopped "Clockify could not be reached"))
                        (t (problem op (format "Clockify refused it (HTTP %s)"
                                               (car answer)))
                           (finish (list op)))))))))
                (_ (error "Unknown operation %s" type)))))
        (org-clockify-quota-error
         (setq stopped (concat "Hourly request limit reached: " (nth 1 err))))
        (error (setq stopped (error-message-string err)))))
    (list :done done :left left :stopped stopped :problems (nreverse problems))))

(defun org-clockify-sync--finish-create (op record known context)
  "Write the ID of RECORD, now in Clockify, below the clock of the create OP.
KNOWN gains the ID, so that the entry is not matched again."
  (let ((marker (plist-get op :marker))
        (old-id (plist-get (plist-get op :org) :id))
        (id (plist-get record :id)))
    (puthash id t known)
    (org-clockify-sync--write-id marker id)
    (org-clockify-sync--save (marker-buffer marker))
    (when old-id (org-clockify-sync--forget old-id))
    (org-clockify-sync--remember-agreement (plist-get op :org) record context)))

(defun org-clockify-sync--run (ops from context &optional pairs known)
  "Carry out OPS from a sync whose range starts at FROM.
PAIRS are (ORG . REMOTE) records already matched; where they agree, that is
remembered for the next sync.  KNOWN is a hash of the Clockify IDs seen in
the review.  Return a plist describing what happened."
  (let* ((stored (org-clockify--read-data "state.eld"))
         (org-clockify-sync--state (copy-tree (plist-get stored :entries)))
         (org-clockify-sync--aliases (copy-tree (plist-get stored :aliases)))
         (org-clockify-sync--backup-directory nil)
         (org-clockify-sync--backed-up nil)
         (fresh (make-hash-table :test 'equal))
         (known (if known (copy-hash-table known) (make-hash-table :test 'equal)))
         (created (make-hash-table :test 'equal))
         (org-done 0) problems prepared sent)
    ;; Any failure up to here leaves both sides untouched.
    (when ops
      (dolist (remote (org-clockify-sync--fetch-entries
                       (- from 86400) (+ (floor (float-time)) 86400)))
        (puthash (plist-get remote :id) remote fresh)))
    ;; Entries that some Org clock already points to are spoken for.
    (let ((files (org-clockify-sync--sync-files)))
      (when ops
        (maphash (lambda (id _) (puthash id t known))
                 (org-clockify-sync--ids-elsewhere files))
        (dolist (clock (plist-get (org-clockify-sync--scan files) :clocks))
          (when (plist-get clock :id) (puthash (plist-get clock :id) t known)))))
    (setq prepared (org-clockify-sync--prepare ops fresh)
          problems (cdr prepared))
    (dolist (pair pairs)
      (org-clockify-sync--remember-agreement (car pair) (cdr pair) context))
    ;; Org first: it costs nothing and cannot run into the limit.
    (dolist (op (seq-remove #'org-clockify-sync--remote-op-p (car prepared)))
      (condition-case err
          (progn (org-clockify-sync--apply-to-org op created context)
                 (cl-incf org-done))
        (error (push (format "%s: %s" (org-clockify-sync--op-name op)
                             (error-message-string err))
                     problems))))
    (org-clockify-sync--save-state)
    (setq sent (org-clockify-sync--send
                (seq-filter #'org-clockify-sync--remote-op-p (car prepared))
                fresh known from context))
    (org-clockify-sync--save-state)
    (list :org-done org-done
          :clockify-done (plist-get sent :done)
          :left (plist-get sent :left)
          :stopped (plist-get sent :stopped)
          :problems (append problems (plist-get sent :problems))
          :backup org-clockify-sync--backup-directory)))

(defun org-clockify-sync--report (result)
  "Return the text that describes RESULT of `org-clockify-sync--run'."
  (concat
   (propertize "Clockify Sync finished\n\n" 'face 'org-clockify-sync-section)
   (format "Changed in Org:       %d\n" (plist-get result :org-done))
   (format "Changed in Clockify:  %d\n" (plist-get result :clockify-done))
   (when (plist-get result :stopped)
     (format "\nStopped early: %s\n" (plist-get result :stopped)))
   (when (plist-get result :left)
     (format "Saved for later: %d.  Run M-x org-clockify-sync again to resume.\n"
             (length (plist-get result :left))))
   (when (plist-get result :problems)
     (concat "\nNot done:\n"
             (mapconcat (lambda (text) (format "  - %s\n" text))
                        (plist-get result :problems) "")))
   (when (plist-get result :backup)
     (format "\nOrg files as they were before: %s\n"
             (abbreviate-file-name (plist-get result :backup))))
   "\ng rescan   q quit\n"))

;;;; Review buffer

(defface org-clockify-sync-section '((t :inherit bold))
  "Face for section titles in the sync review."
  :group 'org-clockify)

(defvar-local org-clockify-sync--session nil
  "Plist describing the sync under review: records, context and range.")

(defvar-local org-clockify-sync--ticks nil
  "Alist of row key to t or nil, where the user changed the default.")

(defvar-local org-clockify-sync--choices nil
  "Alist of row key to (OPTION DATA), what the user chose for that row.")

(defvar-local org-clockify-sync--result nil
  "The rows, pairs and operations currently shown, as a plist.
Nil once they have been applied.")

(defvar org-clockify-sync-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "SPC") #'org-clockify-sync-toggle)
    (define-key map (kbd "c") #'org-clockify-sync-choose)
    (define-key map (kbd "p") #'org-clockify-sync-choose-project)
    (define-key map (kbd "RET") #'org-clockify-sync-visit)
    (define-key map (kbd "g") #'org-clockify-sync-refresh)
    (define-key map (kbd "x") #'org-clockify-sync-apply)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "j") #'next-line)
    (define-key map (kbd "k") #'previous-line)
    map)
  "Keymap for `org-clockify-sync-mode'.")

(define-derived-mode org-clockify-sync-mode special-mode "Clockify-Sync"
  "Review what a Clockify sync would change.
\\{org-clockify-sync-mode-map}"
  (setq truncate-lines t))

(declare-function evil-set-initial-state "evil-core")
(with-eval-after-load 'evil
  ;; Evil would otherwise take over SPC, c, p and x.
  (evil-set-initial-state 'org-clockify-sync-mode 'emacs))

(defun org-clockify-sync--describe-times (record)
  "Return the day and times of RECORD for display."
  (let ((start (plist-get record :start)) (end (plist-get record :end)))
    (concat (format-time-string "%a %-d %b %H:%M" start)
            "–" (if end (format-time-string "%H:%M" end) "running"))))

(defun org-clockify-sync--describe-heading (heading)
  "Return the file and outline path of HEADING for display."
  (format "%s: %s"
          (file-name-nondirectory (plist-get heading :file))
          (mapconcat #'identity (plist-get heading :olp) " / ")))

(defun org-clockify-sync--project-name (project-id)
  "Return the display name of PROJECT-ID."
  (if project-id (org-clockify--project-name-by-id project-id) "no project"))

(defun org-clockify-sync--describe-push (row context)
  "Describe which fields the push ROW sends, given CONTEXT."
  (let ((org (plist-get row :org)) (remote (plist-get row :remote)))
    (mapconcat
     (lambda (field)
       (pcase field
         (:times (format "%s ⇒ %s" (org-clockify-sync--describe-times remote)
                         (org-clockify-sync--describe-times org)))
         (:name (format "name \"%s\" ⇒ \"%s\"" (plist-get remote :name)
                        (plist-get org :name)))
         (:project (format "project %s ⇒ %s"
                           (org-clockify-sync--project-name (plist-get remote :project-id))
                           (org-clockify-sync--project-name
                            (org-clockify-sync--org-project org context))))
         (:task "link the task of the same name")))
     (plist-get row :fields) "; ")))

(defun org-clockify-sync--describe-row (row context)
  "Return the text shown for ROW, given CONTEXT."
  (let* ((org (plist-get row :org))
         (remote (plist-get row :remote))
         (name (or (plist-get org :name) (plist-get remote :name)))
         (name (if (string-empty-p (or name "")) "(no description)" name))
         (org-times (and (plist-get org :start) (org-clockify-sync--describe-times org)))
         (remote-times (and (plist-get remote :start)
                            (org-clockify-sync--describe-times remote))))
    (pcase (plist-get row :kind)
      ('set-project
       (format "%s  → %s%s  [%d]" name
               (if (plist-get row :project-id)
                   (org-clockify-sync--project-name (plist-get row :project-id))
                 "?  press p to choose")
               (if (plist-get row :reason) (format "  (%s)" (plist-get row :reason)) "")
               (plist-get row :count)))
      ('push (format "Org → Clockify  edit   %s  %s" name
                     (org-clockify-sync--describe-push row context)))
      ('push-new (format "Org → Clockify  new    %s  %s  in %s" name org-times
                         (org-clockify-sync--project-name
                          (or (plist-get row :project-id)
                              (plist-get context :default-project)))))
      ('pull-times (format "Clockify → Org  time   %s  %s ⇒ %s"
                           name org-times remote-times))
      ('pull-new (format "Clockify → Org  new    \"%s\"  %s  under %s"
                         (plist-get remote :name) remote-times
                         (org-clockify-sync--describe-heading org)))
      ('link (format "Same entry      link   %s  %s" name org-times))
      ('conflict-times (format "Times differ     %s   Org %s | Clockify %s"
                               name org-times remote-times))
      ('conflict-name (format "Names differ     Org \"%s\" | Clockify \"%s\"  %s"
                              (plist-get org :name) (plist-get remote :name) org-times))
      ('conflict-project
       (format "Projects differ  %s  %s   Org %s | Clockify %s" name org-times
               (org-clockify-sync--project-name (plist-get org :project-id))
               (org-clockify-sync--project-name (plist-get remote :project-id))))
      ('maybe-same (format "Same entry?      %s  %s   %d possible in Clockify"
                           name org-times (length (plist-get row :remotes))))
      ('no-heading
       (format "%s  \"%s\"  %s%s"
               (if (plist-get row :ambiguous) "Several headings" "No heading      ")
               (plist-get remote :name) remote-times
               (if (plist-get row :headings)
                   (format "   e.g. %s" (org-clockify-sync--describe-heading
                                         (car (plist-get row :headings))))
                 "")))
      ('deleted-org (format "Deleted in Org   \"%s\"  %s is still in Clockify"
                            (plist-get remote :name) remote-times))
      ('deleted-remote (format "Not in Clockify  %s  %s has an ID Clockify doesn't know"
                               name org-times))
      ('still-running (format "Still running    %s  %s was never stopped in Clockify"
                              name org-times))
      ('duplicate-id (format "Repeated ID      %s  %d clock lines share one Clockify ID"
                             name (length (plist-get row :clocks))))
      (kind (format "%s %s" kind name)))))

(defun org-clockify-sync--describe-choice (row choice)
  "Return the text shown after ROW for CHOICE, which is (OPTION DATA)."
  (let ((data (cadr choice)))
    (format "   ⇒ %s%s"
            (cdr (assoc (car choice) (plist-get row :choices)))
            (cond ((null data) "")
                  ((keywordp (car data))
                   (concat ": " (org-clockify-sync--describe-heading data)))
                  (t (format ": \"%s\" in %s" (cdr data)
                             (file-name-nondirectory (car data))))))))

(defun org-clockify-sync--ticked-p (row)
  "Return non-nil if ROW is ticked in the current review."
  (let ((changed (assoc (plist-get row :key) org-clockify-sync--ticks)))
    (pcase (plist-get row :section)
      ('safe (if changed (cdr changed) t))
      ('project (plist-get row :chosen))
      (_ (and (assoc (plist-get row :key) org-clockify-sync--choices) t)))))

(defun org-clockify-sync--render ()
  "Recompute the rows and redraw the review buffer."
  (let* ((session org-clockify-sync--session)
         (context (plist-get session :context))
         (result (org-clockify-sync--analyze
                  (plist-get session :orgs) (plist-get session :remotes) context))
         (rows (org-clockify-sync--restrict (plist-get result :rows)
                                            (plist-get session :direction)
                                            (plist-get session :filter)))
         (ops (org-clockify-sync--ops
               rows #'org-clockify-sync--ticked-p
               (lambda (row)
                 (cdr (assoc (plist-get row :key) org-clockify-sync--choices)))
               context))
         (ops (seq-filter
               (lambda (op)
                 (pcase (plist-get session :direction)
                   ('org (not (org-clockify-sync--remote-op-p op)))
                   (_ t)))
               ops))
         (available (org-clockify--requests-available))
         (line (line-number-at-pos))
         (inhibit-read-only t))
    (setq org-clockify-sync--result
          (list :rows rows :pairs (plist-get result :pairs) :ops ops))
    (erase-buffer)
    (insert (propertize (pcase (plist-get session :direction)
                          ('org "Clockify Sync (Clockify → Org only)")
                          ('clockify "Clockify Sync (Org → Clockify only)")
                          (_ "Clockify Sync")) 'face 'org-clockify-sync-section)
            (format-time-string "  %-d %b" (plist-get context :from))
            (format-time-string " – %-d %b %Y" (1- (plist-get context :to)))
            "\n"
            (format "Ticked rows need about %d requests; %s\n"
                    (org-clockify-sync--cost ops)
                    (if available
                        (format "%d available this hour (%d kept for timers)"
                                available org-clockify-request-reserve)
                      "no hourly limit set"))
            "SPC tick   c choose   p project   RET visit   g rescan   x apply   q quit\n")
    (dolist (warning (plist-get session :warnings))
      (insert (propertize (concat "! " warning "\n") 'face 'warning)))
    (dolist (section '((project . "Projects to confirm")
                       (safe . "Safe changes")
                       (choice . "Needs your choice")))
      (let ((found (seq-filter (lambda (row) (eq (plist-get row :section) (car section)))
                               rows)))
        (when found
          (insert "\n" (propertize (format "%s (%d)\n" (cdr section) (length found))
                                   'face 'org-clockify-sync-section))
          (dolist (row found)
            (let ((choice (assoc (plist-get row :key) org-clockify-sync--choices))
                  (start (point)))
              (insert "  " (if (org-clockify-sync--ticked-p row) "[x] " "[ ] ")
                      (org-clockify-sync--describe-row row context)
                      (if choice
                          (org-clockify-sync--describe-choice row (cdr choice))
                        "")
                      "\n")
              (put-text-property start (point) 'org-clockify-sync-row row))))))
    (unless rows (insert "\nNothing to change.\n"))
    (insert (format "\nAlready in sync: %d\n" (plist-get result :in-sync)))
    (when (plist-get result :ignored)
      (insert "Ignored: "
              (mapconcat (lambda (item) (format "%d %s" (cdr item) (car item)))
                         (plist-get result :ignored) ", ")
              "\n"))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun org-clockify-sync--row-at-point ()
  "Return the row at point, or signal a user error."
  (or (get-text-property (line-beginning-position) 'org-clockify-sync-row)
      (user-error "No entry on this line")))

(defun org-clockify-sync--set-project (org project-id)
  "Choose PROJECT-ID for the heading of ORG in this review only."
  (let* ((context (plist-get org-clockify-sync--session :context))
         (heading (org-clockify-sync--heading-id org))
         (others (seq-remove (lambda (item) (equal (car item) heading))
                             (plist-get context :project-choices))))
    ;; Load the project's tasks once, so that a task of the same name is found.
    (when (and project-id (not (assoc project-id (plist-get context :tasks))))
      (condition-case err
          (setq context
                (plist-put context :tasks
                           (cons (cons project-id (org-clockify-sync--tasks project-id))
                                 (plist-get context :tasks))))
        ((org-clockify-quota-error org-clockify-api-error)
         (message "Task names were not loaded: %s" (error-message-string err)))))
    (setq context (plist-put context :project-choices
                             (if project-id
                                 (cons (cons heading project-id) others)
                               others)))
    (setq org-clockify-sync--session
          (plist-put org-clockify-sync--session :context context))))

(defun org-clockify-sync-toggle ()
  "Tick or untick the row at point."
  (interactive)
  (let ((row (org-clockify-sync--row-at-point)))
    (pcase (plist-get row :section)
      ('safe
       (let ((ticked (org-clockify-sync--ticked-p row)))
         (setf (alist-get (plist-get row :key) org-clockify-sync--ticks
                          nil nil #'equal)
               (not ticked))))
      ('project
       (cond ((plist-get row :chosen)
              (org-clockify-sync--set-project (plist-get row :org) nil))
             ((plist-get row :project-id)
              (org-clockify-sync--set-project (plist-get row :org)
                                              (plist-get row :project-id)))
             (t (user-error "No suggestion here; press p to choose a project"))))
      (_ (if (assoc (plist-get row :key) org-clockify-sync--choices)
             (setq org-clockify-sync--choices
                   (assoc-delete-all (plist-get row :key) org-clockify-sync--choices))
           (user-error "Press c to choose what to do"))))
    (org-clockify-sync--render)))

(defun org-clockify-sync--read-heading (row)
  "Ask for the Org heading that the entry of ROW belongs to."
  (let* ((remote (plist-get row :remote))
         (headings (plist-get (plist-get org-clockify-sync--session :context) :headings))
         (likely (cdr (org-clockify-sync--find-headings (plist-get remote :key)
                                                        headings)))
         (seen (make-hash-table :test 'equal))
         (table (mapcar
                 (lambda (heading)
                   (let* ((label (org-clockify-sync--describe-heading heading))
                          (count (puthash label (1+ (gethash label seen 0)) seen)))
                     (cons (if (= count 1) label (format "%s  <%d>" label count))
                           heading)))
                 (append likely (seq-remove (lambda (h) (memq h likely)) headings))))
         (label (completing-read
                 (format "Heading for \"%s\": " (plist-get remote :name))
                 (lambda (string predicate action)
                   (if (eq action 'metadata)
                       ;; Keep the likely headings first.
                       '(metadata (display-sort-function . identity))
                     (complete-with-action action table string predicate)))
                 nil t)))
    (or (cdr (assoc label table)) (user-error "No heading chosen"))))

(defun org-clockify-sync--read-new-heading (row)
  "Ask where to create a heading for ROW.  Return (FILE . TITLE)."
  (let* ((files (mapcar (lambda (file) (cons (file-name-nondirectory file) file))
                        (org-clockify-sync--sync-files)))
         (file (cdr (assoc (completing-read "Create it at the end of: " files nil t)
                           files)))
         (title (string-trim (read-string "Heading: "
                                          (plist-get (plist-get row :remote) :name)))))
    (when (or (null file) (string-empty-p title) (string-match-p "\n" title))
      (user-error "A new heading needs a file and a title"))
    (cons file title)))

(defun org-clockify-sync--rows-named-like (row)
  "Return the undecided rows without a heading that have the name of ROW."
  (let ((key (plist-get (plist-get row :remote) :key)))
    (and (eq (plist-get row :kind) 'no-heading)
         (not (string-empty-p key))
         (seq-filter
          (lambda (other)
            (and (not (equal (plist-get other :key) (plist-get row :key)))
                 (eq (plist-get other :kind) 'no-heading)
                 (equal key (plist-get (plist-get other :remote) :key))
                 (not (assoc (plist-get other :key) org-clockify-sync--choices))))
          (plist-get org-clockify-sync--result :rows)))))

(defun org-clockify-sync-choose ()
  "Choose what to do with the row at point.
A heading chosen for a Clockify entry is also used for the other undecided
entries of the same name; press SPC on one of them to leave it out."
  (interactive)
  (let* ((row (org-clockify-sync--row-at-point))
         (choices (plist-get row :choices)))
    (cond
     ((eq (plist-get row :section) 'project) (org-clockify-sync-choose-project))
     ((null choices) (user-error "Nothing to choose here; SPC ticks or unticks it"))
     ((eq (plist-get row :kind) 'duplicate-id)
      (org-clockify-sync-visit)
      (message "Delete the extra copy or its clockify: line, then press g in the review"))
     (t
      (let* ((labels (append (mapcar #'cdr choices) '("Skip")))
             (label (completing-read "What should happen? " labels nil t))
             (option (car (rassoc label choices)))
             (data (cond ((or (memq option '(pick move))
                              (and (eq option 'restore)
                                   (eq (plist-get row :kind) 'deleted-org)))
                          (org-clockify-sync--read-heading row))
                         ((eq option 'create)
                          (org-clockify-sync--read-new-heading row)))))
        (setq org-clockify-sync--choices
              (assoc-delete-all (plist-get row :key) org-clockify-sync--choices))
        (when option
          (let ((others (org-clockify-sync--rows-named-like row)))
            (dolist (each (cons row others))
              (push (list (plist-get each :key) option data)
                    org-clockify-sync--choices))
            (when others
              (message "Also used for %d other entries named \"%s\"" (length others)
                       (plist-get (plist-get row :remote) :name)))))
        (org-clockify-sync--render))))))

(defun org-clockify-sync-choose-project ()
  "Choose the Clockify project for the heading at point.
Nothing is written yet; the review is updated to show the effect."
  (interactive)
  (let* ((row (org-clockify-sync--row-at-point))
         (org (plist-get row :org)))
    (unless (eq (plist-get row :kind) 'set-project)
      (user-error "Choose projects in the \"Projects to confirm\" section"))
    (let* ((projects (seq-remove (lambda (p) (plist-get p :archived))
                                 org-clockify-projects))
           (names (mapcar (lambda (p) (cons (org-clockify--format-project-name p) p))
                          projects))
           (name (completing-read (format "Project for \"%s\": " (plist-get org :name))
                                  names nil t nil 'org-clockify-project-history)))
      (org-clockify-sync--set-project org (plist-get (cdr (assoc name names)) :id))
      (org-clockify-sync--render))))

(defun org-clockify-sync-visit ()
  "Show the Org clock or heading of the row at point in another window."
  (interactive)
  (let* ((row (org-clockify-sync--row-at-point))
         (org (or (plist-get row :org) (car (plist-get row :headings)))))
    (unless org (user-error "This entry is not in Org"))
    (find-file-other-window (plist-get org :file))
    (widen)
    (goto-char (or (plist-get org :pos) (plist-get org :heading-pos)))
    (org-fold-show-context 'agenda)))

(defun org-clockify-sync--confirm (ops)
  "Ask whether to carry out OPS."
  (let* ((remote (seq-count #'org-clockify-sync--remote-op-p ops))
         (cost (org-clockify-sync--cost ops))
         (available (org-clockify--requests-available))
         (deletions (seq-count (lambda (op) (memq (plist-get op :type) '(remove delete)))
                               ops)))
    (and (y-or-n-p
          (format "Change %d in Org and %d in Clockify, using about %d requests%s? "
                  (- (length ops) remote) remote cost
                  (if (and available (> cost available))
                      (format " (%d available; the rest is saved for later)" available)
                    "")))
         (or (zerop deletions)
             (yes-or-no-p (format "This permanently deletes %d time entries.  Continue? "
                                  deletions))))))

(defun org-clockify-sync--show-report (result)
  "Replace the current review with the outcome RESULT."
  (let ((inhibit-read-only t))
    (setq org-clockify-sync--result nil)
    (erase-buffer)
    (insert (org-clockify-sync--report result))
    (goto-char (point-min))))

(defun org-clockify-sync-apply ()
  "Carry out the ticked rows, after asking."
  (interactive)
  (unless org-clockify-sync--result
    (user-error "Already applied; press g to compare again"))
  (let* ((session org-clockify-sync--session)
         (context (plist-get session :context))
         (ops (plist-get org-clockify-sync--result :ops))
         (known (make-hash-table :test 'equal)))
    (dolist (remote (plist-get session :remotes))
      (puthash (plist-get remote :id) t known))
    (when (or (null ops) (org-clockify-sync--confirm ops))
      (message "Clockify: syncing...")
      (org-clockify-sync--show-report
       (org-clockify-sync--run
        ops (plist-get context :from) context
        ;; Pairs without an ID in Org are not linked yet.
        (seq-filter (lambda (pair) (plist-get (car pair) :id))
                    (plist-get org-clockify-sync--result :pairs))
        known))
      (message "Clockify: sync finished"))))

;;;; Commands

(defun org-clockify-sync--day-start (time)
  "Return the start of the local day containing TIME."
  (let ((day (decode-time time)))
    (floor (float-time (encode-time (list 0 0 0 (nth 3 day) (nth 4 day) (nth 5 day)
                                          nil -1 nil))))))

(defun org-clockify-sync--days-ago (days)
  "Return the start of the local day that was DAYS ago."
  (let ((day (decode-time)))
    (floor (float-time (encode-time (list 0 0 0 (- (nth 3 day) days) (nth 4 day)
                                          (nth 5 day) nil -1 nil))))))

(defun org-clockify-sync--read-start ()
  "Return the start of the range to sync.
A numeric prefix argument is a number of days; otherwise ask."
  (if current-prefix-arg
      (org-clockify-sync--days-ago (prefix-numeric-value current-prefix-arg))
    (let* ((ranges (mapcar (lambda (days) (format "Last %d days" days))
                           (sort (seq-uniq (list 7 14 30 org-clockify-sync-days)) #'<)))
           (choice (completing-read
                    "Sync clocks from: " (append ranges '("Custom start date"))
                    nil t nil nil (format "Last %d days" org-clockify-sync-days))))
      (if (string-match "[0-9]+" choice)
          (org-clockify-sync--days-ago (string-to-number (match-string 0 choice)))
        (org-clockify-sync--day-start
         (org-read-date nil t nil "Sync clocks since"))))))

(defun org-clockify-sync--ensure-setup ()
  "Make sure the workspace, user and projects are known."
  (unless org-clockify-workspace-id
    (user-error "No Clockify workspace set; use `org-clockify-set-workspace'"))
  (unless org-clockify-user-id
    (let ((cached (org-clockify--cache-get 'user)))
      (setq org-clockify-user-id
            (if cached (car cached)
              (org-clockify--cache-put
               'user (alist-get 'id (org-clockify-sync--get "user")))))))
  (let ((cached (org-clockify--cache-get 'projects)))
    (setq org-clockify-projects
          (if cached (car cached)
            (org-clockify--cache-put
             'projects
             (mapcar (lambda (p)
                       (list :id (alist-get 'id p)
                             :name (alist-get 'name p)
                             :client (alist-get 'clientName p)
                             :archived (eq (alist-get 'archived p) t)))
                     (org-clockify-sync--get
                      (format "workspaces/%s/projects" org-clockify-workspace-id)
                      '(("page-size" . "999")))))))))

(defun org-clockify-sync--collect (from to)
  "Read Org and Clockify between FROM and TO and return a review session."
  (org-clockify-sync--ensure-setup)
  (let* ((files (org-clockify-sync--sync-files))
         (scan (org-clockify-sync--scan files))
         (orgs (plist-get scan :clocks))
         (remotes (org-clockify-sync--fetch-entries (- from 86400) (+ to 86400)))
         (default (org-clockify-get-default-project-id))
         (state (org-clockify--read-data "state.eld"))
         warnings lookups tasks)
    ;; IDs we expected in this range but did not get back.
    (let ((ids (org-clockify-sync--unresolved-ids orgs remotes from to)))
      (condition-case err
          (dolist (id (seq-take ids org-clockify-sync--max-lookups))
            (push (cons id (org-clockify-sync--lookup id)) lookups))
        ((org-clockify-quota-error org-clockify-api-error)
         (push (format "Stopped checking missing entries: %s"
                       (error-message-string err))
               warnings)))
      (when (> (length ids) (length lookups))
        (push (format "%d Org clocks have an ID that was not checked in Clockify"
                      (- (length ids) (length lookups)))
              warnings)))
    ;; Task lists, only for projects that Org clocks in this range use.
    (let ((projects
           (delete-dups
            (delq nil
                  (mapcar (lambda (org)
                            (and (org-clockify-sync--in-range-p org from to)
                                 (org-clockify-sync--real-project
                                  (plist-get org :project-id)
                                  (list :default-project default))))
                          orgs)))))
      (condition-case err
          (dolist (id (seq-take projects org-clockify-sync--max-lookups))
            (push (cons id (org-clockify-sync--tasks id)) tasks))
        ((org-clockify-quota-error org-clockify-api-error)
         (push (format "Some task names were not loaded: %s"
                       (error-message-string err))
               warnings))))
    (when (and org-clockify-default-project-name (null default))
      (push (format "Default project \"%s\" was not found in Clockify"
                    org-clockify-default-project-name)
            warnings))
    (list :orgs orgs
          :remotes remotes
          :warnings (nreverse warnings)
          :context
          (list :from from :to to
                :state (plist-get state :entries)
                :aliases (plist-get state :aliases)
                :headings (plist-get scan :headings)
                :elsewhere (org-clockify-sync--ids-elsewhere files)
                :lookups lookups
                :tasks tasks
                :default-project default
                :active-projects
                (mapcar (lambda (p) (plist-get p :id))
                        (seq-remove (lambda (p) (plist-get p :archived))
                                    org-clockify-projects))
                :project-choices nil))))

(defun org-clockify-sync--start (from &optional direction filter)
  "Open a review of the clocks since FROM.
DIRECTION is `org' or `clockify' to change only that side.  FILTER, if
given, is called with a row and says whether to show it."
  (if (org-clockify-sync--handle-queue)
      nil
    (let ((session (org-clockify-sync--collect from (floor (float-time))))
          (buffer (get-buffer-create "*Clockify Sync*")))
      (with-current-buffer buffer
        (org-clockify-sync-mode)
        (setq org-clockify-sync--session
              (append session (list :direction direction :filter filter)))
        (org-clockify-sync--render)
        (goto-char (point-min)))
      (pop-to-buffer buffer))))

(defun org-clockify-sync--handle-queue ()
  "Offer to resume or discard work left over from an earlier sync.
Return non-nil if it was resumed."
  (let ((queue (org-clockify--read-data "queue.eld")))
    (when (and queue (equal (plist-get queue :workspace) org-clockify-workspace-id))
      (let* ((ops (plist-get queue :ops))
             (choice (completing-read
                      (format "%d approved changes are waiting to be sent (about %d requests): "
                              (length ops) (org-clockify-sync--cost ops))
                      '("Resume" "Discard and compare again") nil t nil nil "Resume")))
        (if (not (equal choice "Resume"))
            (progn (org-clockify-sync--save-queue nil nil nil) nil)
          (org-clockify-sync--ensure-setup)
          (let* ((from (plist-get queue :from))
                 (context (list :from from :to (floor (float-time))
                                :default-project (org-clockify-get-default-project-id)))
                 (known (make-hash-table :test 'equal))
                 (result (progn
                           (dolist (id (plist-get queue :known)) (puthash id t known))
                           (org-clockify-sync--run ops from context nil known))))
            (with-current-buffer (get-buffer-create "*Clockify Sync*")
              (org-clockify-sync-mode)
              (setq org-clockify-sync--session (list :context context))
              (org-clockify-sync--show-report result)
              (pop-to-buffer (current-buffer))))
          t)))))

;;;###autoload
(defun org-clockify-sync (from)
  "Review and merge the clocks since FROM between Org and Clockify.
Interactively, ask for the range; a numeric prefix argument is a number of
days.  Nothing changes until you press x in the review."
  (interactive (list (org-clockify-sync--read-start)))
  (org-clockify-sync--start from))

;;;###autoload
(defun org-clockify-pull (from)
  "Like `org-clockify-sync' since FROM, but only change Org."
  (interactive (list (org-clockify-sync--read-start)))
  (org-clockify-sync--start from 'org))

;;;###autoload
(defun org-clockify-push-all (from)
  "Like `org-clockify-sync' since FROM, but only send Org clocks to Clockify.
Confirming a project still saves it as a property of the Org heading, and
new entries still get their Clockify ID in Org."
  (interactive (list (org-clockify-sync--read-start)))
  (org-clockify-sync--start from 'clockify))

;;;###autoload
(defun org-clockify-push (from)
  "Like `org-clockify-push-all' since FROM, for the subtree at point."
  (interactive (list (org-clockify-sync--read-start)))
  (unless (and (derived-mode-p 'org-mode) buffer-file-name
               (not (org-before-first-heading-p)))
    (user-error "Not under a heading of an Org file"))
  (let ((file (file-truename buffer-file-name))
        (olp (mapcar #'substring-no-properties (org-get-outline-path t))))
    (unless (member file (org-clockify-sync--sync-files))
      (user-error "This file is not one of the files to sync"))
    (org-clockify-sync--start
     from 'clockify
     (lambda (row)
       (let ((org (plist-get row :org)))
         (and org
              (equal file (plist-get org :file))
              (equal olp (seq-take (plist-get org :olp) (length olp)))))))))

(define-obsolete-function-alias 'org-clockify-sync-preview #'org-clockify-sync
  "2026-12")

(defun org-clockify-sync-refresh ()
  "Read Org and Clockify again, keeping the project choices made here."
  (interactive)
  (let* ((old org-clockify-sync--session)
         (context (plist-get old :context))
         (session (org-clockify-sync--collect (plist-get context :from)
                                              (floor (float-time)))))
    (setq session
          (plist-put session :context
                     (plist-put (plist-get session :context) :project-choices
                                (plist-get context :project-choices))))
    (setq org-clockify-sync--session
          (append session (list :direction (plist-get old :direction)
                                :filter (plist-get old :filter)))
          org-clockify-sync--ticks nil
          org-clockify-sync--choices nil)
    (org-clockify-sync--render)))

(defun org-clockify-sync-self-test ()
  "Check on one throwaway entry that Clockify keeps every field on a bulk edit.
Creates an entry one minute long, edits it, compares and deletes it.  This
uses 3 requests and touches no other entry."
  (interactive)
  (org-clockify-sync--ensure-setup)
  (when (y-or-n-p "Create, edit and delete one test entry in Clockify (3 requests)? ")
    (let* ((name "org-clockify self-test (safe to delete)")
           (start (- (floor (float-time)) 120))
           (project (plist-get (seq-find (lambda (p) (not (plist-get p :archived)))
                                         org-clockify-projects)
                               :id))
           (tag (plist-get (car org-clockify-tags) :id))
           (entries (format "workspaces/%s/time-entries" org-clockify-workspace-id))
           (answer (funcall org-clockify-sync-write-function 'POST entries
                            `(("start" . ,(org-clockify--format-time start))
                              ("end" . ,(org-clockify--format-time (+ start 60)))
                              ("description" . ,name)
                              ("projectId" . ,project)
                              ("tagIds" . ,(if tag (vector tag) []))
                              ("billable" . t))))
           (entry (car (org-clockify-sync--response-records (cdr answer))))
           (outcome "did not finish"))
      (unless entry
        (user-error "Clockify did not create the test entry (HTTP %s)" (car answer)))
      (unwind-protect
          (let* ((op (list :type 'edit :remote entry :fields '(:times)
                           :org (list :start start :end (+ start 3660))))
                 (payload (org-clockify-sync--payload op))
                 (edit (funcall org-clockify-sync-write-function 'PUT
                                (format "workspaces/%s/user/%s/time-entries"
                                        org-clockify-workspace-id org-clockify-user-id)
                                (vector payload)))
                 (record (car (org-clockify-sync--response-records (cdr edit)))))
            (setq outcome
                  (cond ((null record)
                         (format "bulk edit not confirmed (HTTP %s); sync will edit one by one"
                                 (car edit)))
                        ((org-clockify-sync--payload-mismatch payload record)
                         (format "PROBLEM: Clockify changed the %s"
                                 (string-join (org-clockify-sync--payload-mismatch
                                               payload record)
                                              ", ")))
                        (t "passed: bulk edits keep every field"))))
        (let ((status (car (funcall org-clockify-sync-write-function 'DELETE
                                    (concat entries "/" (plist-get entry :id)) nil))))
          (message "Clockify self-test %s.%s" outcome
                   (if (and status (<= 200 status 299)) "  Test entry deleted."
                     (format "  Please delete the entry \"%s\" by hand." name))))))))

(provide 'org-clockify-sync)
;;; org-clockify-sync.el ends here
