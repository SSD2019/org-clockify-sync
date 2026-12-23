;;; org-clockify-sync-test.el --- Tests for the Clockify sync  -*- lexical-binding: t; -*-

;; Run from the project directory, with the `request' package on the path:
;;   emacs -Q --batch -L /path/to/request -L . \
;;     -l test/org-clockify-sync-test.el -f ert-run-tests-batch-and-exit
;; No test contacts Clockify: the API function is always replaced.

(require 'ert)
(require 'cl-lib)
(require 'org-clockify)
(require 'org-clockify-sync)

(defun ocst-time (string)
  "Return the Unix time of the local time STRING."
  (floor (float-time (date-to-time string))))

(defconst ocst-from (ocst-time "2026-12-08 00:00:00"))
(defconst ocst-to (ocst-time "2026-12-23 00:00:00"))

(defun ocst-remote (id name start end &rest props)
  "Make an entry record ID called NAME from START to END, plus PROPS."
  (append props
          (list :id id :name name :key (org-clockify-sync--normalize name)
                :start (ocst-time start) :end (and end (ocst-time end)))))

(defmacro ocst-with-org (contents &rest body)
  "Run BODY with `file' visiting an Org file holding CONTENTS, and `scan'.
All package data goes to a temporary directory."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "ocst" t))))
          (file (expand-file-name "notes.org" dir))
          (org-clockify-data-directory (expand-file-name "data/" dir))
          (org-clockify-sync-files (list file))
          (org-clockify-workspace-id "ws")
          (org-clockify-user-id "me")
          (org-clockify-api-key "test")
          (org-clockify-default-project-name "unassigned")
          (org-clockify-projects '((:id "p0" :name "unassigned")
                                   (:id "p1" :name "Study")
                                   (:id "p2" :name "Papers")))
          (org-inhibit-startup t))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,contents))
           (let ((scan (org-clockify-sync--scan (list file))))
             (ignore scan)
             ,@body))
       (when (find-buffer-visiting file)
         (with-current-buffer (find-buffer-visiting file)
           (set-buffer-modified-p nil)
           (kill-buffer)))
       (delete-directory dir t))))

(defun ocst-analyze (scan remotes &rest context)
  "Analyze SCAN against REMOTES with extra CONTEXT."
  (org-clockify-sync--analyze
   (plist-get scan :clocks) remotes
   (append context
           (list :from ocst-from :to ocst-to :headings (plist-get scan :headings)
                 :default-project "p0" :active-projects '("p0" "p1" "p2")))))

(defun ocst-kinds (result)
  "Return the kinds of the rows of RESULT, without project rows."
  (remq 'set-project (mapcar (lambda (r) (plist-get r :kind))
                             (plist-get result :rows))))

(defun ocst-row (result kind)
  "Return the first row of KIND in RESULT."
  (seq-find (lambda (r) (eq kind (plist-get r :kind))) (plist-get result :rows)))

(defun ocst-base (id name start end &optional project)
  "Return a state item for ID with NAME, START, END and PROJECT."
  (list id :name name :start (ocst-time start) :end (ocst-time end)
        :project-id project))

(defconst ocst-one "* TODO [#A] Draft intro [1/2] :work:
:LOGBOOK:
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:50] =>  0:50
  clockify:aa1
:END:
")

;;;; Scanning

(ert-deftest ocst-scan-assigns-clock-to-own-heading ()
  (ocst-with-org "* Parent
:PROPERTIES:
:org-clockify-project-id: p1
:END:
** Child
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:50] =>  0:50
* Other
CLOCK: [2026-12-15 Tue 10:00]
"
    (let ((clocks (plist-get scan :clocks)))
      (should (= 2 (length clocks)))
      (should (equal "Child" (plist-get (car clocks) :name)))
      (should (equal '("Parent" "Child") (plist-get (car clocks) :olp)))
      (should (equal "p1" (plist-get (car clocks) :project-id)))
      (should-not (plist-get (cadr clocks) :end))
      (should-not (plist-get (cadr clocks) :project-id)))))

(ert-deftest ocst-scan-reads-id-and-name ()
  (ocst-with-org ocst-one
    (let ((clock (car (plist-get scan :clocks))))
      (should (equal "aa1" (plist-get clock :id)))
      (should (equal "draft intro" (plist-get clock :key)))
      (should (= (ocst-time "2026-12-14 10:00:00") (plist-get clock :start))))))

(ert-deftest ocst-scan-skips-examples-and-leaves-file-alone ()
  (ocst-with-org "* A
#+begin_example
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:50] =>  0:50
#+end_example
"
    (should-not (plist-get scan :clocks))
    (should-not (buffer-modified-p (find-buffer-visiting file)))))

(ert-deftest ocst-normalize ()
  (should (equal "read paper now"
                 (org-clockify-sync--normalize " Read  [[https://x.y][Paper]] now [50%] "))))

;;;; Times and merging

(ert-deftest ocst-seconds-do-not-count-as-a-change ()
  (ocst-with-org ocst-one
    (let ((result (ocst-analyze scan (list (ocst-remote "aa1" "Draft intro"
                                                        "2026-12-14 10:00:41"
                                                        "2026-12-14 10:51:02")))))
      (should-not (ocst-kinds result))
      (should (= 1 (plist-get result :in-sync))))))

(ert-deftest ocst-one-sided-edits-and-conflicts ()
  (ocst-with-org ocst-one
    (let ((remote (list (ocst-remote "aa1" "Draft intro" "2026-12-14 10:00:00"
                                     "2026-12-14 10:30:00"))))
      ;; Clockify still has the old value: Org was edited.
      (let ((row (ocst-row (ocst-analyze scan remote :state
                                         (list (ocst-base "aa1" "Draft intro"
                                                          "2026-12-14 10:00:00"
                                                          "2026-12-14 10:30:00")))
                           'push)))
        (should (equal '(:times) (plist-get row :fields))))
      ;; Org still has the old value: Clockify was edited.
      (should (equal '(pull-times)
                     (ocst-kinds (ocst-analyze scan remote :state
                                               (list (ocst-base "aa1" "Draft intro"
                                                                "2026-12-14 10:00:00"
                                                                "2026-12-14 10:50:00"))))))
      ;; Both were edited.
      (should (equal '(conflict-times)
                     (ocst-kinds (ocst-analyze scan remote :state
                                               (list (ocst-base "aa1" "Draft intro"
                                                                "2026-12-14 10:00:00"
                                                                "2026-12-14 11:30:00"))))))
      ;; Nothing is known about the last sync.
      (should (equal '(conflict-times) (ocst-kinds (ocst-analyze scan remote)))))))

(ert-deftest ocst-edits-to-different-ends-conflict ()
  (should (eq 'conflict
              (org-clockify-sync--merge-times
               '(:start 0 :end 6000) '(:start 1200 :end 3600) '(:start 0 :end 3600)))
          )
  (should (eq 'pull
              (org-clockify-sync--merge-times
               '(:start 0 :end 3600) '(:start 1200 :end 6000) '(:start 0 :end 3600)))))

(ert-deftest ocst-names ()
  (ocst-with-org ocst-one
    (let ((remote (list (ocst-remote "aa1" "Old name" "2026-12-14 10:00:00"
                                     "2026-12-14 10:50:00"))))
      (should (equal '(:name)
                     (plist-get (ocst-row (ocst-analyze
                                           scan remote :state
                                           (list (ocst-base "aa1" "Old name"
                                                            "2026-12-14 10:00:00"
                                                            "2026-12-14 10:50:00")))
                                          'push)
                                :fields)))
      (should (equal '(conflict-name)
                     (ocst-kinds (ocst-analyze
                                  scan remote :state
                                  (list (ocst-base "aa1" "Draft intro"
                                                   "2026-12-14 10:00:00"
                                                   "2026-12-14 10:50:00")))))))))

;;;; Matching

(defconst ocst-no-id "* Review notes
CLOCK: [2026-12-14 Mon 14:00]--[2026-12-14 Mon 14:45] =>  0:45
")

(ert-deftest ocst-links-equal-entries-without-id ()
  (ocst-with-org ocst-no-id
    (should (equal '(link)
                   (ocst-kinds (ocst-analyze
                                scan (list (ocst-remote "bb1" "review notes"
                                                        "2026-12-14 14:00:20"
                                                        "2026-12-14 14:45:10"))))))))

(ert-deftest ocst-ambiguous-matches-are-asked-about ()
  (ocst-with-org ocst-no-id
    ;; Two equal entries in Clockify.
    (let ((row (ocst-row (ocst-analyze
                          scan (list (ocst-remote "bb1" "Review notes" "2026-12-14 14:00:00"
                                                  "2026-12-14 14:45:00")
                                     (ocst-remote "bb2" "Review notes" "2026-12-14 14:00:00"
                                                  "2026-12-14 14:45:00")))
                         'maybe-same)))
      (should (= 2 (length (plist-get row :remotes)))))
    ;; Same time, other name.
    (should (equal '(maybe-same)
                   (ocst-kinds (ocst-analyze
                                scan (list (ocst-remote "bb1" "Something"
                                                        "2026-12-14 14:00:00"
                                                        "2026-12-14 14:45:00"))))))
    ;; Same name, never stopped in Clockify.
    (should (equal '(maybe-same)
                   (ocst-kinds (ocst-analyze
                                scan (list (ocst-remote "bb1" "Review notes"
                                                        "2026-12-14 14:00:00" nil))))))))

(ert-deftest ocst-new-on-each-side ()
  (ocst-with-org ocst-no-id
    (should (equal '(push-new pull-new)
                   (ocst-kinds (ocst-analyze
                                scan (list (ocst-remote "bb1" "Review notes"
                                                        "2026-12-16 09:00:00"
                                                        "2026-12-16 09:30:00"))))))))

(ert-deftest ocst-headings-for-clockify-entries ()
  (ocst-with-org "* A\n** Reading\n* B\n** Reading\n* Phone calls\n"
    (let ((repeated (ocst-row (ocst-analyze
                               scan (list (ocst-remote "c1" "Reading" "2026-12-16 09:00:00"
                                                       "2026-12-16 09:30:00")))
                              'no-heading))
          (similar (ocst-row (ocst-analyze
                              scan (list (ocst-remote "c2" "Phone call" "2026-12-16 09:00:00"
                                                      "2026-12-16 09:30:00")))
                             'no-heading)))
      (should (plist-get repeated :ambiguous))
      (should (= 2 (length (plist-get repeated :headings))))
      (should-not (plist-get similar :ambiguous))
      (should (equal "Phone calls" (plist-get (car (plist-get similar :headings)) :name))))
    ;; An empty description never matches a heading by itself.
    (should (equal '(no-heading)
                   (ocst-kinds (ocst-analyze
                                scan (list (ocst-remote "c3" "" "2026-12-16 09:00:00"
                                                        "2026-12-16 09:30:00"))))))))

(ert-deftest ocst-remembered-heading-is-used ()
  (ocst-with-org "* Calls\n"
    (let ((id (org-clockify-sync--heading-id (car (plist-get scan :headings)))))
      (should (equal '(pull-new)
                     (ocst-kinds (ocst-analyze
                                  scan (list (ocst-remote "c1" "Ring the bank"
                                                          "2026-12-16 09:00:00"
                                                          "2026-12-16 09:30:00"))
                                  :aliases (list (cons "ring the bank" id)))))))))

;;;; Deletions, duplicates, ignored entries

(ert-deftest ocst-deletions-are-asked-about ()
  (ocst-with-org ocst-one
    (should (equal '(deleted-remote)
                   (ocst-kinds (ocst-analyze scan nil :lookups '(("aa1" . missing))))))
    ;; Not looked up: say so instead of guessing.
    (let ((result (ocst-analyze scan nil)))
      (should-not (ocst-kinds result))
      (should (equal 1 (cdr (assoc "not checked in Clockify"
                                   (plist-get result :ignored)))))))
  (ocst-with-org "* Draft intro\n"
    (let ((remote (list (ocst-remote "aa1" "Draft intro" "2026-12-14 10:00:00"
                                     "2026-12-14 10:50:00")))
          (elsewhere (make-hash-table :test 'equal)))
      (should (equal '(deleted-org)
                     (ocst-kinds (ocst-analyze scan remote :state
                                               (list (ocst-base "aa1" "Draft intro"
                                                                "2026-12-14 10:00:00"
                                                                "2026-12-14 10:50:00"))))))
      (puthash "aa1" "old.org_archive" elsewhere)
      (should-not (ocst-kinds (ocst-analyze scan remote :elsewhere elsewhere))))))

(ert-deftest ocst-moved-outside-the-range-is-not-missing ()
  (ocst-with-org ocst-one
    (let ((moved (ocst-remote "aa1" "Draft intro" "2026-11-02 10:00:00"
                              "2026-11-02 10:50:00")))
      (should (equal '(conflict-times)
                     (ocst-kinds (ocst-analyze scan nil :lookups
                                               (list (cons "aa1" moved)))))))))

(ert-deftest ocst-duplicate-ids ()
  (ocst-with-org (concat ocst-one "* Copy
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:50] =>  0:50
  clockify:aa1
")
    (should (equal '(duplicate-id)
                   (ocst-kinds (ocst-analyze
                                scan (list (ocst-remote "aa1" "Draft intro"
                                                        "2026-12-14 10:00:00"
                                                        "2026-12-14 10:50:00"))))))))

(ert-deftest ocst-zero-and-running-are-ignored ()
  (ocst-with-org "* A
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:00] =>  0:00
CLOCK: [2026-12-15 Tue 10:00]
"
    (let ((result (ocst-analyze scan (list (ocst-remote "z" "A" "2026-12-16 10:00:00"
                                                        "2026-12-16 10:00:20")))))
      (should-not (ocst-kinds result))
      (should (equal 2 (cdr (assoc "zero-minute" (plist-get result :ignored)))))
      (should (equal 1 (cdr (assoc "still running" (plist-get result :ignored))))))))

(ert-deftest ocst-range-is-respected ()
  (ocst-with-org "* A
CLOCK: [2026-11-14 Sat 10:00]--[2026-11-14 Sat 11:00] =>  1:00
"
    (should-not (ocst-kinds (ocst-analyze
                             scan (list (ocst-remote "z" "B" "2026-12-07 10:00:00"
                                                     "2026-12-07 11:00:00")))))))

;;;; Projects and tasks

(ert-deftest ocst-project-suggestions ()
  (ocst-with-org ocst-one
    (let* ((times '("2026-12-14 10:00:00" "2026-12-14 10:50:00"))
           (entry (lambda (project)
                    (ocst-remote "aa1" "Draft intro" (car times) (cadr times)
                                 :project-id project)))
           (older (ocst-remote "old" "Draft intro" "2026-12-07 10:00:00"
                               "2026-12-07 11:00:00" :project-id "p2")))
      (let ((row (ocst-row (ocst-analyze scan (list (funcall entry "p1"))) 'set-project)))
        (should (equal "p1" (plist-get row :project-id))))
      (let ((row (ocst-row (ocst-analyze scan (list (funcall entry "p0") older))
                           'set-project)))
        (should (equal "p2" (plist-get row :project-id)))
        (should (equal "same name used before" (plist-get row :reason))))
      ;; "unassigned" is not evidence.
      (let ((row (ocst-row (ocst-analyze scan (list (funcall entry "p0"))) 'set-project)))
        (should row)
        (should-not (plist-get row :project-id))))))

(ert-deftest ocst-choosing-a-project-updates-the-entry ()
  (ocst-with-org ocst-one
    (let* ((id (org-clockify-sync--heading-id (car (plist-get scan :clocks))))
           (result (ocst-analyze
                    scan (list (ocst-remote "aa1" "Draft intro" "2026-12-14 10:00:00"
                                            "2026-12-14 10:50:00" :project-id "p0"))
                    :project-choices (list (cons id "p1"))
                    :tasks '(("p1" (:id "t1" :name "Draft Intro"))))))
      (should (equal '(:project :task)
                     (plist-get (ocst-row result 'push) :fields)))
      (should (plist-get (ocst-row result 'set-project) :chosen)))))

(ert-deftest ocst-project-differences ()
  (ocst-with-org "* Draft intro
:PROPERTIES:
:org-clockify-project-id: p1
:END:
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:50] =>  0:50
  clockify:aa1
"
    (let ((entry (lambda (project)
                   (list (ocst-remote "aa1" "Draft intro" "2026-12-14 10:00:00"
                                      "2026-12-14 10:50:00" :project-id project)))))
      (should (equal '(push) (ocst-kinds (ocst-analyze scan (funcall entry "p0")))))
      (should (equal '(conflict-project)
                     (ocst-kinds (ocst-analyze scan (funcall entry "p2")))))
      (should-not (ocst-kinds (ocst-analyze scan (funcall entry "p1")))))))

;;;; Requests

(defun ocst-json-entry (id)
  "Return parsed JSON for an entry called ID."
  `((id . ,id) (description . "A") (billable . :json-false) (type . "REGULAR")
    (tagIds . []) (projectId) (taskId)
    (timeInterval (start . "2026-12-14T10:00:00Z") (end . "2026-12-14T11:00:00Z"))))

(ert-deftest ocst-fetch-follows-pages ()
  (ocst-with-org ""
    (let* ((org-clockify-sync--page-size 2)
           (calls 0)
           (org-clockify-sync-api-function
            (lambda (_endpoint params)
              (cl-incf calls)
              (pcase (cdr (assoc "page" params))
                ("1" (vector (ocst-json-entry "a") (ocst-json-entry "b")))
                (_ (vector (ocst-json-entry "c")
                           ))))))
      (should (equal '("a" "b" "c")
                     (mapcar (lambda (r) (plist-get r :id))
                             (org-clockify-sync--fetch-entries 0 1))))
      (should (= 2 calls)))))

(ert-deftest ocst-failures-are-never-empty-results ()
  (ocst-with-org ""
    (cl-letf (((symbol-function 'org-clockify--make-get-request)
               (lambda (&rest _) (make-request-response :status-code 500
                                                        :error-thrown '(error . x)))))
      (should-error (org-clockify-sync--fetch-entries 0 1)
                    :type 'org-clockify-api-error))
    (cl-letf (((symbol-function 'org-clockify--make-get-request)
               (lambda (&rest _) (make-request-response :status-code 404
                                                        :error-thrown '(error . x)))))
      (should (eq 'missing (org-clockify-sync--lookup "x"))))))

(ert-deftest ocst-requests-are-counted-and-reserved ()
  (ocst-with-org ""
    (let ((org-clockify-requests-per-hour 10) (org-clockify-request-reserve 6) (sent 0))
      (cl-letf (((symbol-function 'request)
                 (lambda (&rest _) (cl-incf sent)
                   (make-request-response :status-code 200 :data []))))
        (should (= 4 (org-clockify--requests-available)))
        (dotimes (_ 4) (org-clockify-sync--api "user"))
        (should (= 0 (org-clockify--requests-available)))
        (should-error (org-clockify-sync--api "user") :type 'org-clockify-quota-error)
        (should (= 4 sent))
        ;; A live timer still gets through.
        (org-clockify--make-post-request "x" "{}")
        (should (= 5 sent))
        (should (= 5 (length (org-clockify--recent-requests)))))
      ;; Requests older than an hour no longer count.
      (org-clockify--write-data "requests.eld" (list (- (float-time) 3700)))
      (should (= 4 (org-clockify--requests-available))))))

(ert-deftest ocst-cost ()
  ;; One request to read again, two creations, and two bulk edits.
  (let ((ops (append '((:type create) (:type create) (:type link) (:type insert))
                     (make-list 51 '(:type edit)))))
    (should (= 5 (org-clockify-sync--cost ops)))
    (should (= 0 (org-clockify-sync--cost nil)))))

(ert-deftest ocst-daylight-saving ()
  (let ((zone (getenv "TZ")))
    (unwind-protect
        (progn
          (set-time-zone-rule "America/New_York")
          (ocst-with-org "* A
CLOCK: [2026-11-01 Sun 00:30]--[2026-11-01 Sun 03:30] =>  4:00
"
            (let ((clock (car (plist-get scan :clocks))))
              (should (= (* 4 3600) (- (plist-get clock :end) (plist-get clock :start)))))))
      (set-time-zone-rule zone))))

;;;; The whole preview

(ert-deftest ocst-preview-end-to-end ()
  (ocst-with-org (concat ocst-one ocst-no-id)
    (org-clockify--cache-put 'projects org-clockify-projects)
    (org-clockify--cache-put "tasks-p1" nil)
    (let* ((before (with-temp-buffer (insert-file-contents file) (buffer-string)))
           (utc (lambda (s) (org-clockify--format-time (ocst-time s))))
           (requests 0)
           (org-clockify-sync-api-function
            (lambda (endpoint _params)
              (cl-incf requests)
              (should (string-match-p "/user/me/time-entries\\'" endpoint))
              (vector
               `((id . "aa1") (description . "Draft intro") (projectId . "p0")
                 (timeInterval (start . ,(funcall utc "2026-12-14 10:00:00"))
                               (end . ,(funcall utc "2026-12-14 10:50:00"))))
               `((id . "cc1") (description . "Phone") (projectId . "p1")
                 (timeInterval (start . ,(funcall utc "2026-12-15 10:00:00"))
                               (end . ,(funcall utc "2026-12-15 10:20:00"))))))))
      (save-window-excursion
        (cl-letf (((symbol-function 'float-time)
                   (let ((real (symbol-function 'float-time)))
                     (lambda (&optional time)
                       (if time (funcall real time) (float ocst-to))))))
          (org-clockify-sync-preview ocst-from))
        (with-current-buffer "*Clockify Sync*"
          (let ((text (buffer-string)))
            (should (string-match-p "Projects to confirm (2)" text))
            (should (string-match-p "Org → Clockify  new    Review notes" text))
            (should (string-match-p "No heading.*Phone" text)))
          ;; Unticking the only upload brings the cost to zero.
          (goto-char (point-min))
          (search-forward "new    Review notes")
          (should (string-match-p "need about 2 requests" (buffer-string)))
          (org-clockify-sync-toggle)
          (should (string-match-p "need about 0 requests" (buffer-string)))
          ;; Choosing a project shows the edit it causes.
          (goto-char (point-min))
          (search-forward "Draft intro [1/2]  →")
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _) "nil::Study")))
            (org-clockify-sync-choose-project))
          (should (string-match-p "project unassigned ⇒ Study" (buffer-string)))
          )
        (kill-buffer "*Clockify Sync*"))
      (should (= 1 requests))
      (should (equal before (with-temp-buffer (insert-file-contents file)
                                              (buffer-string))))
      (should-not (buffer-modified-p (find-buffer-visiting file))))))

;;;; Applying, against a fake Clockify
;;
;; The fake replaces `request' itself, so request counting, JSON and status
;; handling are the real code.

(defvar ocst-server nil "Hash of ID to entry JSON alist.")
(defvar ocst-calls nil "List of (METHOD URL), newest first.")
(defvar ocst-fault nil
  "Function called with METHOD and URL; a returned status replaces the answer.")
(defvar ocst-lose-answer nil "If non-nil, creations work but no answer arrives.")

(defun ocst-put (id name start end &rest fields)
  "Store entry ID in the fake server with NAME, START, END and FIELDS."
  (puthash id
           (append fields
                   `((id . ,id) (description . ,name) (type . "REGULAR")
                     (timeInterval
                      (start . ,(org-clockify--format-time (ocst-time start)))
                      (end . ,(and end (org-clockify--format-time (ocst-time end)))))))
           ocst-server))

(defun ocst-store (id data)
  "Replace entry ID by DATA as sent to the server; omitted fields are lost."
  (puthash id
           `((id . ,id) (description . ,(alist-get 'description data))
             (projectId . ,(alist-get 'projectId data))
             (taskId . ,(alist-get 'taskId data))
             (tagIds . ,(or (alist-get 'tagIds data) []))
             (billable . ,(or (alist-get 'billable data) :json-false))
             (type . "REGULAR")
             (timeInterval (start . ,(alist-get 'start data))
                           (end . ,(alist-get 'end data))))
           ocst-server))

(cl-defun ocst-request (url &key type params data sync &allow-other-keys)
  "Answer as Clockify would to a TYPE request for URL."
  (should sync)
  (push (list type url) ocst-calls)
  (let* ((fault (and ocst-fault (funcall ocst-fault type url)))
         (body (and data (json-read-from-string data)))
         (id (and (string-match "/time-entries/\\([^/]+\\)\\'" url)
                  (match-string 1 url)))
         (answer (lambda (status &optional value)
                   (make-request-response
                    :status-code status :data value
                    :error-thrown (and (not (and status (< status 300)))
                                       '(error . "fake"))))))
    (cond
     (fault (funcall answer (and (numberp fault) fault)))
     ((equal type "POST")
      (let ((new (format "new%d" (hash-table-count ocst-server))))
        (ocst-store new body)
        (if ocst-lose-answer (funcall answer nil)
          (funcall answer 201 (gethash new ocst-server)))))
     ((and (equal type "PUT") (vectorp body))
      (seq-doseq (item body) (ocst-store (alist-get 'id item) item))
      (funcall answer 200 (vconcat (mapcar (lambda (item)
                                             (gethash (alist-get 'id item) ocst-server))
                                           body))))
     ((equal type "PUT")
      (ocst-store id body)
      (funcall answer 200 (gethash id ocst-server)))
     ((equal type "DELETE")
      (remhash id ocst-server) (funcall answer 204))
     (id (if (gethash id ocst-server) (funcall answer 200 (gethash id ocst-server))
           (funcall answer 404)))
     ((string-suffix-p "/time-entries" url)
      (funcall answer 200
               (let (found)
                 (maphash
                  (lambda (_ entry)
                    (let ((start (alist-get 'start (alist-get 'timeInterval entry))))
                      (when (and (string< (cdr (assoc "start" params)) start)
                                 (string< start (cdr (assoc "end" params))))
                        (push entry found))))
                  ocst-server)
                 (vconcat found))))
     ((string-suffix-p "/tasks" url)
      (funcall answer 200 [((id . "t1") (name . "Draft intro"))]))
     (t (error "Unexpected request %s %s" type url)))))

(defmacro ocst-with-server (contents &rest body)
  "Like `ocst-with-org' for CONTENTS, with a fake Clockify, around BODY.
The current time is `ocst-to'."
  (declare (indent 1))
  `(ocst-with-org ,contents
     (org-clockify--cache-put 'projects org-clockify-projects)
     (let ((ocst-server (make-hash-table :test 'equal))
           (ocst-calls nil) (ocst-fault nil) (ocst-lose-answer nil)
           (org-clockify-tags nil)
           (real (symbol-function 'float-time)))
       (save-window-excursion
         (cl-letf (((symbol-function 'request) #'ocst-request)
                   ((symbol-function 'float-time)
                    (lambda (&optional time)
                      (if time (funcall real time) (float ocst-to))))
                   ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                   ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
           (unwind-protect (progn ,@body)
             (when (get-buffer "*Clockify Sync*") (kill-buffer "*Clockify Sync*"))))))))

(defun ocst-sync (&optional answers command)
  "Run COMMAND, answer ANSWERS and apply.  Return the final buffer text.
ANSWERS is a list of (TEXT . REPLIES): on the row containing TEXT, press c
\(or p for a project) and give REPLIES in turn; REPLIES nil means SPC."
  (funcall (or command #'org-clockify-sync) ocst-from)
  (with-current-buffer "*Clockify Sync*"
    (dolist (answer answers)
      (goto-char (point-min))
      (search-forward (car answer))
      (let ((replies (cdr answer)))
        (if (null replies) (org-clockify-sync-toggle)
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (pop replies)))
                    ((symbol-function 'read-string) (lambda (&rest _) (pop replies))))
            (org-clockify-sync-choose)))))
    (org-clockify-sync-apply)
    (buffer-string)))

(defun ocst-text (file)
  "Return the contents of FILE on disk."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun ocst-writes ()
  "Return the methods of the changing requests so far, in order."
  (remove "GET" (nreverse (mapcar #'car ocst-calls))))

(defun ocst-field (id field)
  "Return FIELD of entry ID on the fake server."
  (alist-get field (gethash id ocst-server)))

(defun ocst-end (id)
  "Return the end time of entry ID on the fake server."
  (alist-get 'end (ocst-field id 'timeInterval)))

(defun ocst-should-be-settled ()
  "Check that another sync has nothing to do and sends no changes."
  (setq ocst-calls nil)
  (org-clockify-sync ocst-from)
  (with-current-buffer "*Clockify Sync*"
    (should-not (seq-remove (lambda (row) (eq 'set-project (plist-get row :kind)))
                            (plist-get org-clockify-sync--result :rows)))
    (org-clockify-sync-apply))
  (should-not (ocst-writes)))

(ert-deftest ocst-apply-both-directions ()
  (ocst-with-server (concat ocst-no-id "* Reading\nSome text.\n* Last")
    (ocst-put "r1" "Reading" "2026-12-15 09:00:41" "2026-12-15 09:31:02")
    (ocst-put "r2" "Last" "2026-12-16 09:00:00" "2026-12-16 10:05:00")
    (let ((before (ocst-text file)) (report (ocst-sync)))
      (should (string-match-p "Changed in Org: +2" report))
      (should (string-match-p "Changed in Clockify: +1" report))
      (should (equal '("POST") (ocst-writes)))
      (should (equal "Review notes" (ocst-field "new2" 'description)))
      (should (equal "p0" (ocst-field "new2" 'projectId)))
      (should (equal (ocst-text file) "* Review notes
CLOCK: [2026-12-14 Mon 14:00]--[2026-12-14 Mon 14:45] =>  0:45
  clockify:new2
* Reading
:LOGBOOK:
CLOCK: [2026-12-15 Tue 09:00]--[2026-12-15 Tue 09:31] =>  0:31
  clockify:r1
:END:
Some text.
* Last
:LOGBOOK:
CLOCK: [2026-12-16 Wed 09:00]--[2026-12-16 Wed 10:05] =>  1:05
  clockify:r2
:END:
"))
      ;; The backup holds the file as it was.
      (let ((backups (directory-files-recursively
                      (expand-file-name "backups" org-clockify-data-directory) ".")))
        (should (= 1 (length backups)))
        (should (equal before (ocst-text (car backups))))))
    (ocst-should-be-settled)))

(ert-deftest ocst-apply-keeps-other-fields ()
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:41" "2026-12-14 10:30:17"
              '(projectId . "p1") '(taskId . "t9") '(tagIds . ["g1" "g2"])
              '(billable . t))
    (ocst-sync '(("Times differ" "Use the Org times")))
    (should (equal '("PUT") (ocst-writes)))
    ;; The start was equal, so Clockify's seconds survive; the end is new.
    (should (equal (org-clockify--format-time (ocst-time "2026-12-14 10:00:41"))
                   (alist-get 'start (ocst-field "aa1" 'timeInterval))))
    (should (equal (org-clockify--format-time (ocst-time "2026-12-14 10:50:00"))
                   (ocst-end "aa1")))
    (should (equal "p1" (ocst-field "aa1" 'projectId)))
    (should (equal "t9" (ocst-field "aa1" 'taskId)))
    (should (equal ["g1" "g2"] (ocst-field "aa1" 'tagIds)))
    (should (eq t (ocst-field "aa1" 'billable)))
    (ocst-should-be-settled)))

(ert-deftest ocst-later-edits-merge-by-themselves ()
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:50:00")
    (ocst-sync)
    ;; Edited in Clockify only.
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 11:20:00")
    (ocst-sync)
    (should (string-match-p "10:00\\]--\\[2026-12-14 Mon 11:20\\] =>  1:20" (ocst-text file)))
    ;; Then edited in Org only.
    (with-current-buffer (find-buffer-visiting file)
      (goto-char (point-min))
      (search-forward "11:20] =>  1:20")
      (replace-match "11:00] =>  1:00")
      (save-buffer))
    (ocst-sync)
    (should (equal (org-clockify--format-time (ocst-time "2026-12-14 11:00:00"))
                   (ocst-end "aa1")))
    (ocst-should-be-settled)))

(ert-deftest ocst-apply-project ()
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:50:00"
              '(projectId . "p0") '(taskId . "old"))
    (ocst-sync '(("Draft intro [1/2]  →" "nil::Study")))
    (should (equal "p1" (ocst-field "aa1" 'projectId)))
    (should (equal "t1" (ocst-field "aa1" 'taskId)))
    (should (string-match-p ":org-clockify-project-id: p1" (ocst-text file)))
    (should (string-match-p ":org-clockify-project-name: Study" (ocst-text file)))
    (ocst-should-be-settled)))

(ert-deftest ocst-apply-choices-for-unmatched ()
  (ocst-with-server "* Calls\n* Other\n"
    (ocst-put "u1" "Ring bank" "2026-12-15 09:00:00" "2026-12-15 09:30:00")
    (ocst-put "u2" "Garden" "2026-12-16 09:00:00" "2026-12-16 09:30:00")
    (ocst-put "u3" "Leave me" "2026-12-17 09:00:00" "2026-12-17 09:30:00")
    (ocst-sync '(("Ring bank" "Pick another heading" "notes.org: Calls")
                 ("Garden" "Create a new heading" "notes.org" "Garden work")))
    (let ((text (ocst-text file)))
      (should (string-match-p "\\* Calls\n:LOGBOOK:\nCLOCK: .*\n  clockify:u1" text))
      (should (string-match-p "\\* Garden work\n:LOGBOOK:\nCLOCK: .*\n  clockify:u2" text))
      (should-not (string-match-p "u3" text)))
    ;; Both choices are remembered by name.
    (ocst-put "u4" "ring bank" "2026-12-18 09:00:00" "2026-12-18 09:30:00")
    (ocst-put "u5" "Garden" "2026-12-18 11:00:00" "2026-12-18 11:30:00")
    (ocst-sync)
    (should (string-match-p "clockify:u4" (ocst-text file)))
    (should (string-match-p "clockify:u5" (ocst-text file)))
    ;; Filing under another name never renames the entry in Clockify...
    (remhash "u3" ocst-server)
    (ocst-should-be-settled)
    ;; ...but renaming the heading afterwards does.
    (with-current-buffer (find-buffer-visiting file)
      (goto-char (point-min)) (search-forward "* Calls") (replace-match "* Phone calls")
      (save-buffer))
    (ocst-sync)
    (should (equal "Phone calls" (ocst-field "u1" 'description)))))

(ert-deftest ocst-one-answer-covers-entries-of-the-same-name ()
  (ocst-with-server "* Something else\n"
    (ocst-put "w1" "workout" "2026-12-15 09:00:00" "2026-12-15 10:40:00")
    (ocst-put "w2" "Workout" "2026-12-16 09:00:00" "2026-12-16 10:19:00")
    (ocst-put "w3" "workout" "2026-12-17 09:00:00" "2026-12-17 10:34:00")
    (ocst-put "w4" "workout" "2026-12-18 09:00:00" "2026-12-18 09:00:20")
    (ocst-put "d1" "doomscroll" "2026-12-19 09:00:00" "2026-12-19 13:24:00")
    ;; One answer for three workouts, then the second one is left out.
    (ocst-sync '(("\"workout\"" "Create a new heading" "notes.org" "workout")
                 ("Wed 16 Dec 09:00")))
    (let ((text (ocst-text file)))
      (should (string-match-p "clockify:w1" text))
      (should (string-match-p "clockify:w3" text))
      (should-not (string-match-p "clockify:\\(w2\\|w4\\|d1\\)" text))
      (should (= 1 (with-temp-buffer (insert text)
                                     (count-matches "^\\* workout$" (point-min) (point-max))))))
    ;; From now on the name matches its heading.
    (ocst-sync)
    (should (string-match-p "clockify:w2" (ocst-text file)))))

(ert-deftest ocst-apply-deletions ()
  (ocst-with-server (concat ocst-one "* Keep\n")
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:50:00")
    (ocst-sync)
    ;; Deleted in Clockify, then deleted from Org by choice.
    (remhash "aa1" ocst-server)
    (ocst-sync '(("Not in Clockify" "Delete the clock from Org too")))
    (should-not (string-match-p "CLOCK\\|clockify" (ocst-text file)))
    (should-not (ocst-writes))
    ;; Deleted in Org, then deleted from Clockify by choice.
    (ocst-put "k1" "Keep" "2026-12-15 10:00:00" "2026-12-15 10:50:00")
    (ocst-sync)
    (with-current-buffer (find-buffer-visiting file)
      (erase-buffer) (insert "* Keep\n") (save-buffer))
    (ocst-sync '(("Deleted in Org" "Delete it from Clockify too")))
    (should (equal '("DELETE") (ocst-writes)))
    (should-not (gethash "k1" ocst-server))
    (ocst-should-be-settled)))

(ert-deftest ocst-restore-replaces-the-old-id ()
  (ocst-with-server ocst-one
    (ocst-sync '(("Not in Clockify" "Create it again in Clockify")))
    (should (string-match-p "=>  0:50\n  clockify:new0\n:END:" (ocst-text file)))
    (should-not (string-match-p "aa1" (ocst-text file)))
    (ocst-should-be-settled)))

(ert-deftest ocst-move-to-another-heading ()
  (ocst-with-server (concat "* Target\n" ocst-one)
    (ocst-put "aa1" "Target work" "2026-12-14 10:00:00" "2026-12-14 10:50:00")
    (ocst-sync '(("Names differ" "Move this clock to another heading"
                  "notes.org: Target")))
    (should (string-match-p "\\`\\* Target\n:LOGBOOK:\nCLOCK: .*\n  clockify:aa1\n:END:\n\\* TODO"
                            (ocst-text file)))
    (should (= 1 (with-temp-buffer (insert (ocst-text file))
                                   (count-matches "CLOCK:" (point-min) (point-max)))))
    (should-not (ocst-writes))
    ;; The choice holds: it is not asked again.
    (ocst-should-be-settled)))

(defconst ocst-three "* A
CLOCK: [2026-12-14 Mon 10:00]--[2026-12-14 Mon 10:50] =>  0:50
CLOCK: [2026-12-15 Tue 10:00]--[2026-12-15 Tue 10:50] =>  0:50
* B
CLOCK: [2026-12-16 Wed 10:00]--[2026-12-16 Wed 10:50] =>  0:50
")

(ert-deftest ocst-limit-reached-then-resumed ()
  (ocst-with-server ocst-three
    (let* ((org-clockify-requests-per-hour 9)  ; 6 kept: fetch, fetch, one POST
           (report (ocst-sync)))
      (should (equal '("POST") (ocst-writes)))
      (should (string-match-p "Hourly request limit reached" report))
      (should (string-match-p "Saved for later: 2" report))
      ;; Lines above moved meanwhile: the rest must still find its clocks.
      (with-current-buffer (find-buffer-visiting file)
        (goto-char (point-min)) (insert "* New first heading\n") (save-buffer))
      ;; An hour later.
      (org-clockify--write-data "requests.eld" nil)
      (let ((org-clockify-requests-per-hour 30))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Resume")))
          (org-clockify-sync ocst-from))
        (should (= 3 (hash-table-count ocst-server)))
        (should-not (org-clockify--read-data "queue.eld"))
        (should (= 3 (with-temp-buffer (insert (ocst-text file))
                                       (count-matches "clockify:new" (point-min)
                                                      (point-max)))))
        (ocst-should-be-settled)))))

(ert-deftest ocst-429-saves-the-rest ()
  (ocst-with-server ocst-three
    (setq ocst-fault (lambda (type _) (and (equal type "POST") 429)))
    (should (string-match-p "Saved for later: 3" (ocst-sync)))
    (should (= 1 (length (ocst-writes))))))

(ert-deftest ocst-lost-answer-does-not-duplicate ()
  (ocst-with-server ocst-no-id
    (setq ocst-lose-answer t)
    (should (string-match-p "no clear answer" (ocst-sync)))
    (should (= 1 (hash-table-count ocst-server)))
    (setq ocst-lose-answer nil ocst-calls nil)
    ;; The next sync links the entry instead of creating another.
    (ocst-sync)
    (should-not (ocst-writes))
    (should (= 1 (hash-table-count ocst-server)))
    (should (string-match-p "clockify:new0" (ocst-text file)))
    (ocst-should-be-settled)))

(ert-deftest ocst-stale-review-is-not-applied ()
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:30:00")
    (org-clockify-sync ocst-from)
    (with-current-buffer "*Clockify Sync*"
      (goto-char (point-min)) (search-forward "Times differ")
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Use the Org times")))
        (org-clockify-sync-choose))
      ;; Somebody edits the entry in Clockify in the meantime.
      (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 12:00:00")
      (org-clockify-sync-apply)
      (should (string-match-p "changed in Clockify after you reviewed" (buffer-string))))
    (should-not (ocst-writes)))
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:30:00")
    (org-clockify-sync ocst-from)
    (with-current-buffer "*Clockify Sync*"
      (goto-char (point-min)) (search-forward "Times differ")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Use the Clockify times")))
        (org-clockify-sync-choose))
      ;; Dropbox replaces the file.
      (with-temp-file file (insert (string-replace "10:50] =>  0:50" "10:55] =>  0:55"
                                                   ocst-one)))
      (set-file-times file (time-add nil 100))
      (org-clockify-sync-apply)
      (should (string-match-p "changed in Org after you reviewed" (buffer-string))))
    (should (string-match-p "10:55" (ocst-text file)))))

(ert-deftest ocst-file-changed-under-unsaved-edits ()
  (ocst-with-server ocst-no-id
    (org-clockify-sync ocst-from)
    (with-current-buffer (find-buffer-visiting file)
      (goto-char (point-max)) (insert "mine\n"))
    (with-temp-file file (insert ocst-no-id "theirs\n"))
    (set-file-times file (time-add nil 100))
    (with-current-buffer "*Clockify Sync*"
      (org-clockify-sync-apply)
      (should (string-match-p "unsaved edits" (buffer-string))))
    (should-not (ocst-writes))
    (should (string-match-p "theirs" (ocst-text file)))))

(ert-deftest ocst-refused-bulk-edit-falls-back-to-single ()
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:30:00")
    (setq ocst-fault (lambda (type url) (and (equal type "PUT")
                                             (string-suffix-p "/time-entries" url)
                                             400)))
    (ocst-sync '(("Times differ" "Use the Org times")))
    (should (equal '("PUT" "PUT") (ocst-writes)))
    (should (equal (org-clockify--format-time (ocst-time "2026-12-14 10:50:00"))
                   (ocst-end "aa1")))
    (ocst-should-be-settled)))

(ert-deftest ocst-failed-read-changes-nothing ()
  (ocst-with-server ocst-one
    (ocst-put "aa1" "Draft intro" "2026-12-14 10:00:00" "2026-12-14 10:30:00")
    (org-clockify-sync ocst-from)
    (with-current-buffer "*Clockify Sync*"
      (goto-char (point-min)) (search-forward "Times differ")
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Use the Clockify times")))
        (org-clockify-sync-choose))
      (setq ocst-fault (lambda (&rest _) 500))
      (should-error (org-clockify-sync-apply) :type 'org-clockify-api-error))
    (should (equal ocst-one (ocst-text file)))))

(ert-deftest ocst-one-direction-commands ()
  (ocst-with-server (concat ocst-no-id "* Reading\n")
    (ocst-put "r1" "Reading" "2026-12-15 09:00:00" "2026-12-15 09:30:00")
    (ocst-sync nil #'org-clockify-pull)
    (should-not (ocst-writes))
    (should (string-match-p "clockify:r1" (ocst-text file)))
    (should-not (string-match-p "clockify:new" (ocst-text file)))
    (ocst-put "r2" "Reading" "2026-12-16 09:00:00" "2026-12-16 09:30:00")
    (ocst-sync nil #'org-clockify-push-all)
    (should (equal '("POST") (ocst-writes)))
    (should-not (string-match-p "clockify:r2" (ocst-text file)))))

(ert-deftest ocst-push-is-limited-to-the-subtree ()
  (ocst-with-server ocst-three
    (with-current-buffer (find-buffer-visiting file)
      (goto-char (point-max))
      (org-clockify-push ocst-from))
    (with-current-buffer "*Clockify Sync*" (org-clockify-sync-apply))
    (should (= 1 (hash-table-count ocst-server)))
    (should (equal "B" (ocst-field "new0" 'description)))))

(ert-deftest ocst-unticked-link-is-left-alone ()
  (ocst-with-server ocst-no-id
    (ocst-put "bb1" "Review notes" "2026-12-14 14:00:00" "2026-12-14 14:45:00")
    (ocst-sync '(("Same entry      link")))
    (should (equal ocst-no-id (ocst-text file)))
    (should-not (ocst-writes))))

(ert-deftest ocst-self-test-cleans-up ()
  (ocst-with-server ""
    (org-clockify-sync-self-test)
    (should (equal '("POST" "PUT" "DELETE") (ocst-writes)))
    (should (= 0 (hash-table-count ocst-server)))))

(provide 'org-clockify-sync-test)
;;; org-clockify-sync-test.el ends here
