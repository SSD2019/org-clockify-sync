;;; org-clockify.el --- A simple Org mode interface to Clockify  -*- lexical-binding: t; -*-

;; Copyright (C) 2024

;; Author:  <mbork@mbork.pl>
;; Keywords: calendar
;; Modified: 2025-2026 by SSD2019 (tasks, estimates, tags, reports, two-way sync)

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A simple Org-mode interface to Clockify, a time-tracking service.
;; Hooks into the Org-mode's clocking mechanism.

;;; Code:

(require 'json)
(require 'request)
(require 'cl-lib)
(require 'org-element)

(defgroup org-clockify nil
  "An Org mode client for Clockify."
  :group 'applications)

(defcustom org-clockify-api-key "Fill this in your init.el"
  "The API key to authenticate at Clockify."
  :type 'string
  :group 'org-clockify)

(defcustom org-clockify-server-url "https://api.clockify.me"
  "The URL of the Clockify server."
  :type 'string
  :group 'org-clockify)

(defcustom org-clockify-default-timeout 10
  "Default Clockify timeout in seconds."
  :type 'number
  :group 'org-clockify)

(defcustom org-clockify-workspace-id nil
  "The default Clockify workspace id."
  :type 'string
  :group 'org-clockify)

(defvar org-clockify-user-id nil
  "The ID of the currently logged-in Clockify user.
Automatically fetched when setting a workspace.")

(defcustom org-clockify-auto-update-estimates t
  "Automatically update task estimates when effort properties change."
  :type 'boolean
  :group 'org-clockify)

(defcustom org-clockify-default-project-name nil
  "The name of the default Clockify project to use when no project is set.
This should match the exact name of a project in your Clockify workspace."
  :type 'string
  :group 'org-clockify)

;; --- Feature 2: Tag support ---
(defvar org-clockify-tags ()
  "Cached list of Clockify workspace tags as (:id :name) plists.")

(defcustom org-clockify-auto-sync-tags t
  "When non-nil, automatically include matching org tags on time entries."
  :type 'boolean
  :group 'org-clockify)

;; --- Feature 3: Modeline timer ---
(defvar org-clockify--modeline-timer nil
  "Timer object for periodic modeline updates.")

(defvar org-clockify--modeline-string ""
  "Current modeline display string for the running timer.")

(defvar org-clockify--clock-heading-marker nil
  "Marker pointing to the heading being clocked.
Saved at clock-in, used at clock-out to annotate the correct CLOCK line.")

;; --- Feature 4: Auto-sync on start ---
(defcustom org-clockify-auto-sync t
  "When non-nil, auto-fetch user-id, projects, and tags when mode is enabled."
  :type 'boolean
  :group 'org-clockify)

;; --- Feature 5: Billable toggle ---
;; Uses org property `org-clockify-billable` with inheritance.

;; --- Feature 6: Retry with backoff ---
(defcustom org-clockify-max-retries 2
  "Maximum number of retries for transient API failures."
  :type 'integer
  :group 'org-clockify)

(defcustom org-clockify-retry-delay 1.0
  "Base delay in seconds between retries (doubles each attempt)."
  :type 'number
  :group 'org-clockify)

;; --- Feature 7: Recent entries ---
(defcustom org-clockify-recent-entries-count 20
  "Number of recent time entries to fetch."
  :type 'integer
  :group 'org-clockify)

;; --- Feature 8: Auto-create tasks ---
(defcustom org-clockify-auto-create-tasks nil
  "When non-nil, auto-create Clockify tasks from heading name on clock-in."
  :type 'boolean
  :group 'org-clockify)

;; --- Feature 11: Two-way sync ---
(defcustom org-clockify-sync-files nil
  "List of org files to search for sync targets.
If nil, uses `org-agenda-files'."
  :type '(repeat file)
  :group 'org-clockify)

(defcustom org-clockify-sync-days 60
  "Number of days that the sync commands offer by default."
  :type 'integer
  :group 'org-clockify)

;; ============================================================
;; Request log and disk cache
;; ============================================================
;; Clockify's free plan allows 30 API requests per hour for the whole
;; workspace, so every request made here is logged with its time and slow
;; moving data (user, projects, tags, tasks) is cached on disk.

(defcustom org-clockify-requests-per-hour 30
  "How many API requests the Clockify plan allows per hour.
The free plan allows 30.  Set to nil on a paid plan."
  :type '(choice (const :tag "No hourly limit" nil) integer)
  :group 'org-clockify)

(defcustom org-clockify-request-reserve 6
  "Requests per hour that a sync leaves unused for live clock-in and clock-out."
  :type 'integer
  :group 'org-clockify)

(defcustom org-clockify-data-directory
  (locate-user-emacs-file ".cache/org-clockify/")
  "Directory for the request log, caches and sync state.
Keep it outside synced folders: it describes this computer only."
  :type 'directory
  :group 'org-clockify)

(defcustom org-clockify-cache-hours 24
  "How long cached projects, tags and tasks stay valid, in hours."
  :type 'number
  :group 'org-clockify)

(defun org-clockify--data-file (name)
  "Return the full path of data file NAME, creating its directory."
  (make-directory org-clockify-data-directory t)
  (expand-file-name name org-clockify-data-directory))

(defun org-clockify--read-data (name)
  "Read the Lisp value stored in data file NAME, or nil if there is none."
  (let ((file (expand-file-name name org-clockify-data-directory)))
    (when (file-readable-p file)
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8-emacs))
          (insert-file-contents file))
        (condition-case nil
            (read (current-buffer))
          (error (message "Clockify: ignoring unreadable %s" file) nil))))))

(defun org-clockify--write-data (name value)
  "Store the Lisp VALUE in data file NAME, replacing it atomically."
  (let* ((file (org-clockify--data-file name))
         (temp (make-temp-file (concat file "."))))
    (let ((coding-system-for-write 'utf-8-emacs)
          (print-length nil) (print-level nil) (print-circle nil))
      (write-region (prin1-to-string value) nil temp nil 'silent))
    (rename-file temp file t)))

(defun org-clockify--recent-requests ()
  "Return the times of the requests logged during the last hour."
  (let ((cutoff (- (float-time) 3600)))
    (seq-filter (lambda (time) (> time cutoff))
                (org-clockify--read-data "requests.eld"))))

(defun org-clockify--log-request ()
  "Record that an API request is being sent now.
Never signals: a logging problem must not stop a live timer."
  (condition-case err
      (org-clockify--write-data
       "requests.eld" (cons (float-time) (org-clockify--recent-requests)))
    (error (message "Clockify: could not log request: %s"
                    (error-message-string err)))))

(defun org-clockify--requests-available ()
  "Return how many requests a sync may still send now, or nil if unlimited."
  (when org-clockify-requests-per-hour
    (max 0 (- org-clockify-requests-per-hour
              org-clockify-request-reserve
              (length (org-clockify--recent-requests))))))

(defun org-clockify--cache-key (name)
  "Return the cache key for NAME, tied to the workspace and API key."
  (list name org-clockify-workspace-id
        (substring (secure-hash 'sha256 (or org-clockify-api-key "")) 0 12)))

(defun org-clockify--cache-put (name value)
  "Cache VALUE under NAME for the current workspace."
  (let ((cache (org-clockify--read-data "cache.eld"))
        (key (org-clockify--cache-key name)))
    (org-clockify--write-data
     "cache.eld"
     (cons (list key (float-time) value)
           (seq-remove (lambda (item) (equal (car item) key)) cache)))
    value))

(defun org-clockify--cache-get (name)
  "Return (VALUE) cached under NAME if it is still fresh, else nil."
  (let ((item (assoc (org-clockify--cache-key name)
                     (org-clockify--read-data "cache.eld"))))
    (when (and item
               (< (- (float-time) (nth 1 item))
                  (* 3600 org-clockify-cache-hours)))
      (list (nth 2 item)))))

(defun org-clockify--load-cached (name variable fetch)
  "Set VARIABLE from the cache entry NAME, or call FETCH to download it."
  (let ((cached (org-clockify--cache-get name)))
    (if cached
        (set variable (car cached))
      (funcall fetch))))

(defun org-clockify--create-url (endpoint)
  "Create the URL for the given ENDPOINT."
  (format "%s/api/v1/%s" org-clockify-server-url endpoint))

(defun org-clockify--make-get-request (endpoint &optional params success-fun error-fun timeout)
  "Make a synchronous request to the Clockify API."
  (org-clockify--log-request)
  (request (org-clockify--create-url endpoint)
    :type "GET"
    :params params
    :sync t
    :parser #'json-read
    :headers `(("X-Api-Key" . ,org-clockify-api-key))
    :success success-fun
    :error error-fun
    :timeout (or timeout org-clockify-default-timeout)))

(defun org-clockify--make-async-get-request (endpoint &optional params success-fun error-fun timeout)
  "Make an asynchronous GET request to the Clockify API."
  (org-clockify--log-request)
  (request (org-clockify--create-url endpoint)
    :type "GET"
    :params params
    :sync nil
    :parser #'json-read
    :headers `(("X-Api-Key" . ,org-clockify-api-key))
    :success success-fun
    :error error-fun
    :timeout (or timeout org-clockify-default-timeout)))

(defun org-clockify--make-post-request (endpoint &optional data success-fun error-fun timeout sync)
  "Make a POST request to the Clockify API.
When SYNC is non-nil, make the request synchronous."
  (org-clockify--log-request)
  (request (org-clockify--create-url endpoint)
    :type "POST"
    :sync sync
    :parser #'json-read
    :headers `(("Content-Type" . "application/json")
	       ("X-Api-Key" . ,org-clockify-api-key))
    :data data
    :success success-fun
    :error error-fun
    :timeout (or timeout org-clockify-default-timeout)))

(defun org-clockify--make-put-request (endpoint &optional data success-fun error-fun timeout sync)
  "Make a PUT request to the Clockify API.
When SYNC is non-nil, make the request synchronous; otherwise async (default)."
  (org-clockify--log-request)
  (request (org-clockify--create-url endpoint)
    :type "PUT"
    :sync (and sync t)
    :parser #'json-read
    :headers `(("Content-Type" . "application/json")
	       ("X-Api-Key" . ,org-clockify-api-key))
    :data data
    :success success-fun
    :error error-fun
    :timeout (or timeout org-clockify-default-timeout)))

(defun org-clockify--make-patch-request (endpoint &optional data success-fun error-fun timeout sync)
  "Make a PATCH request to the Clockify API.
When SYNC is non-nil, make the request synchronous; otherwise async (default)."
  (org-clockify--log-request)
  (request (org-clockify--create-url endpoint)
    :type "PATCH"
    :sync (and sync t)
    :parser #'json-read
    :headers `(("Content-Type" . "application/json")
	       ("X-Api-Key" . ,org-clockify-api-key))
    :data data
    :success success-fun
    :error error-fun
    :timeout (or timeout org-clockify-default-timeout)))

(defun org-clockify--make-delete-request (endpoint &optional success-fun error-fun timeout)
  "Make a synchronous DELETE request to the Clockify API."
  (org-clockify--log-request)
  (request (org-clockify--create-url endpoint)
    :type "DELETE"
    :sync t
    :headers `(("Content-Type" . "application/json")
               ("X-Api-Key" . ,org-clockify-api-key))
    :success success-fun
    :error error-fun
    :timeout (or timeout org-clockify-default-timeout)))

(defvar org-clockify-workspaces ()
  "List of Clockify workspaces.")

(defun org-clockify-get-workspaces ()
  "Download all workspaces."
  (org-clockify--make-get-request
   "workspaces"
   ()
   (cl-function (lambda (&key data &allow-other-keys)
		  (setq org-clockify-workspaces
			(mapcar (lambda (workspace-data)
				  (list :id (alist-get 'id workspace-data)
					:name (alist-get 'name workspace-data)))
				data))
		  (message "Success!")))
   (cl-function (lambda (&key error-thrown &allow-other-keys)
		  (error "Getting workspaces failed because %s" error-thrown)))))

;; --- Feature 2: Tag fetching ---
(defun org-clockify-get-tags ()
  "Fetch and cache all tags for the current workspace."
  (interactive)
  (unless org-clockify-workspace-id
    (error "No workspace set"))
  (org-clockify--make-get-request
   (format "workspaces/%s/tags" org-clockify-workspace-id)
   '(("page-size" . "999"))
   (cl-function (lambda (&key data &allow-other-keys)
                  (setq org-clockify-tags
                        (mapcar (lambda (tag)
                                  (list :id (alist-get 'id tag)
                                        :name (alist-get 'name tag)))
                                data))
                  (org-clockify--cache-put 'tags org-clockify-tags)
                  (message "Clockify: loaded %d tags" (length org-clockify-tags))))
   (cl-function (lambda (&key error-thrown &allow-other-keys)
                  (message "Getting tags failed: %s" error-thrown)))))

(defun org-clockify--resolve-tag-ids ()
  "Return list of Clockify tag IDs matching current heading's org tags."
  (when (and org-clockify-auto-sync-tags org-clockify-tags)
    (let* ((org-tags (org-get-tags))
           (matched-ids '()))
      (dolist (org-tag org-tags)
        (let ((match (seq-find
                      (lambda (ct)
                        (string-equal-ignore-case (plist-get ct :name) org-tag))
                      org-clockify-tags)))
          (when match
            (push (plist-get match :id) matched-ids))))
      (nreverse matched-ids))))

(defun org-clockify-fetch-user-id ()
  "Fetch and store the current user's ID from Clockify."
  (org-clockify--make-get-request
   "user"
   nil
   (cl-function (lambda (&key data &allow-other-keys)
		  (setq org-clockify-user-id (alist-get 'id data))
		  (org-clockify--cache-put 'user org-clockify-user-id)
		  (message "Clockify user ID set: %s" org-clockify-user-id)))
   (cl-function (lambda (&key error-thrown &allow-other-keys)
		  (error "Getting user info failed because %s" error-thrown)))))


(defun org-clockify-set-workspace (&optional refresh)
  "Show the workspaces and let the user choose one of them.
Set its id to `org-clockify-workspace-id'.  With prefix argument,
refresh workspaces.  Refresh the projects."
  (interactive "P")
  (when refresh (org-clockify-get-workspaces))
  (if org-clockify-workspaces
      (progn
	(setq org-clockify-workspace-id
	      (plist-get (seq-find
			  (lambda (entry)
			    (string= (plist-get entry :name)
				     (completing-read "Clockify workspace: "
						      (mapcar (lambda (entry)
								(plist-get entry :name))
							      org-clockify-workspaces)
						      nil t)))
			  org-clockify-workspaces)
			 :id))
	(org-clockify-fetch-user-id)
	(org-clockify-get-projects))
    (error "No workspaces known, try using a prefix argument")))

(defvar org-clockify-projects ()
  "List of projects under the current workspace.")

(defvar org-clockify-tasks ()
  "List of tasks under the current project.")

(defun org-clockify-get-projects ()
  (interactive)
  "Download all projects for `org-clockify-workspace-id'."
  (if org-clockify-workspace-id
      (org-clockify--make-get-request
       (format "workspaces/%s/projects" org-clockify-workspace-id)
       '(("page-size" . "999"))
       (cl-function (lambda (&key data &allow-other-keys)
		      (setq org-clockify-projects
			    (mapcar (lambda (workspace-data)
				      (list :id (alist-get 'id workspace-data)
					    :name (alist-get 'name workspace-data)
					    :client (alist-get 'clientName workspace-data)
					    :archived (eq (alist-get 'archived workspace-data) t)))
				    data))
		      (org-clockify--cache-put 'projects org-clockify-projects)))
       (cl-function (lambda (&key error-thrown &allow-other-keys)
		      (error "Getting projects failed because %s" error-thrown))))
    (error "No workspace set, use `org-clockify-set-workspace' first")))

(defun org-clockify-get-tasks (project-id)
  "Download all tasks for the given PROJECT-ID."
  (if (and org-clockify-workspace-id project-id)
      (org-clockify--make-get-request
       (format "workspaces/%s/projects/%s/tasks" org-clockify-workspace-id project-id)
       '(("page-size" . "999"))
       (cl-function (lambda (&key data &allow-other-keys)
                      (setq org-clockify-tasks
                            (mapcar (lambda (task-data)
                                      (list :id (alist-get 'id task-data)
                                            :name (alist-get 'name task-data)
                                            :project-id project-id))
                                    data))
                      (message "Tasks loaded for project")))
       (cl-function (lambda (&key error-thrown &allow-other-keys)
                      (error "Getting tasks failed because %s" error-thrown))))
    (error "No workspace or project set")))

(defvar org-clockify-project-history nil
  "History variable for `org-clockify-set-project'.")

(defun org-clockify--format-project-name (project-data)
  "Format PROJECT-DATA's name for `org-clockify-set-project'."
  (format "%s::%s"
	  (plist-get project-data :client)
	  (plist-get project-data :name)))

(defun org-clockify-set-project (&optional refresh)
  "Choose the Clockify project for the current headline.
With prefix argument, refresh the project list first."
  (interactive "P")
  (when refresh (org-clockify-get-projects))
  ;; If projects list is empty, automatically fetch projects
  (when (null org-clockify-projects)
    (org-clockify-get-projects))
  (if org-clockify-projects
      (let* ((project-name (completing-read "Clockify project: "
					    (sort (mapcar #'org-clockify--format-project-name
							  org-clockify-projects)
						  #'string<)
					    nil t nil 'org-clockify-project-history))
	     (project (seq-find (lambda (project-data)
				  (string= (org-clockify--format-project-name project-data)
					   project-name))
				org-clockify-projects)))
	(org-set-property "org-clockify-project-client" (plist-get project :client))
	(org-set-property "org-clockify-project-name" (plist-get project :name))
	(org-set-property "org-clockify-project-id" (plist-get project :id)))
    (error "No projects known, try using a prefix argument")))

(defun org-clockify--set-file-property (key value)
  "Set or replace the file-level `#+PROPERTY: KEY VALUE' line.
If VALUE is nil, remove any existing line for KEY."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((re (format "^#\\+PROPERTY:[ \t]+%s\\(?:[ \t].*\\)?$"
                        (regexp-quote key)))
            (case-fold-search t))
        (cond
         ((re-search-forward re nil t)
          (if value
              (replace-match (format "#+PROPERTY: %s %s" key value) t t)
            (delete-region (line-beginning-position)
                           (min (point-max) (1+ (line-end-position))))))
         (value
          ;; Insert after the leading block of #+ keyword lines.
          (goto-char (point-min))
          (while (looking-at "^#\\+")
            (forward-line 1))
          (unless (bolp) (insert "\n"))
          (insert (format "#+PROPERTY: %s %s\n" key value))))))))

;;;###autoload
(defun org-clockify-set-file-project (&optional refresh)
  "Choose the Clockify project for the whole file.
Writes `#+PROPERTY:' lines at the top of the buffer, which every
headline inherits.  A project set on a headline with
`org-clockify-set-project' overrides it.  With prefix argument,
refresh the project list first."
  (interactive "P")
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org buffer"))
  (when refresh (org-clockify-get-projects))
  (when (null org-clockify-projects)
    (org-clockify-get-projects))
  (unless org-clockify-projects
    (error "No projects known, try using a prefix argument"))
  (let* ((project-name (completing-read "Clockify project for file: "
                                        (sort (mapcar #'org-clockify--format-project-name
                                                      org-clockify-projects)
                                              #'string<)
                                        nil t nil 'org-clockify-project-history))
         (project (seq-find (lambda (project-data)
                              (string= (org-clockify--format-project-name project-data)
                                       project-name))
                            org-clockify-projects)))
    (org-clockify--set-file-property "org-clockify-project-client"
                                     (plist-get project :client))
    (org-clockify--set-file-property "org-clockify-project-name"
                                     (plist-get project :name))
    (org-clockify--set-file-property "org-clockify-project-id"
                                     (plist-get project :id))
    ;; Make the new file-level properties visible immediately.
    (org-set-regexps-and-options)
    (message "File project set to: %s" project-name)))

(defun org-clockify-set-default-project-name (&optional refresh)
  "Set the default project name by selecting from available projects.
With prefix argument, refresh the project list first."
  (interactive "P")
  (when refresh (org-clockify-get-projects))
  ;; If projects list is empty, automatically fetch projects
  (when (null org-clockify-projects)
    (org-clockify-get-projects))
  (if org-clockify-projects
      (let* ((project-name (completing-read "Default Clockify project: "
					    (sort (mapcar (lambda (project-data)
							      (plist-get project-data :name))
							  org-clockify-projects)
						  #'string<)
					    nil t))
	     (project (seq-find (lambda (project-data)
				  (string= (plist-get project-data :name)
					   project-name))
				org-clockify-projects)))
	(setq org-clockify-default-project-name (plist-get project :name))
	(message "Default project set to: %s" (plist-get project :name)))
    (error "No projects known, try using a prefix argument")))

(defvar org-clockify-task-history nil
  "History variable for `org-clockify-set-task'.")

(defun org-clockify-set-task (&optional refresh)
  "Choose the Clockify task for the current headline.
With prefix argument, refresh the task list first."
  (interactive "P")
  (let ((project-id (org-clockify-get-project-id)))
    (unless project-id
      (error "No project set for this heading. Use `org-clockify-set-project' first"))
    (when refresh (org-clockify-get-tasks project-id))
    ;; If tasks list is empty, automatically fetch tasks
    (when (null org-clockify-tasks)
      (org-clockify-get-tasks project-id))
    (if org-clockify-tasks
        (let* ((task-name (completing-read "Clockify task: "
                                          (sort (mapcar (lambda (task-data)
                                                         (plist-get task-data :name))
                                                       org-clockify-tasks)
                                               #'string<)
                                          nil t nil 'org-clockify-task-history))
               (task (seq-find (lambda (task-data)
                                (string= (plist-get task-data :name) task-name))
                              org-clockify-tasks)))
          (org-set-property "org-clockify-task-name" (plist-get task :name))
          (org-set-property "org-clockify-task-id" (plist-get task :id))
          ;; Calculate and update task estimate if effort estimates are present
          (let* ((total-effort-minutes (org-clockify--calculate-total-effort))
                 (estimate-iso8601 (when total-effort-minutes 
                                   (org-clockify--minutes-to-iso8601 total-effort-minutes))))
            (message "Debug - Set task: Total effort minutes: %s" total-effort-minutes)
            (message "Debug - Set task: ISO8601 estimate: %s" estimate-iso8601)
            (when estimate-iso8601
              (message "Found effort estimates totaling %d minutes (%s)" 
                      total-effort-minutes estimate-iso8601)
              (org-clockify-update-task-estimate (plist-get task :id) estimate-iso8601))))
      (error "No tasks found for this project"))))

(defun org-clockify-create-task (task-name)
  "Create a new task under the current project."
  (interactive "sTask name: ")
  (let ((project-id (org-clockify-get-project-id)))
    (unless project-id
      (error "No project set for this heading. Use `org-clockify-set-project' first"))
    (unless org-clockify-workspace-id
      (error "No workspace set. Use `org-clockify-set-workspace' first"))
    (when (string-empty-p (string-trim task-name))
      (error "Task name cannot be empty"))
    (message "Creating task '%s' in project..." task-name)
    (org-clockify--make-post-request
     (format "workspaces/%s/projects/%s/tasks" org-clockify-workspace-id project-id)
     (json-encode `(("name" . ,task-name)))
     (cl-function 
      (lambda (&key data &allow-other-keys)
        (let ((new-task-id (alist-get 'id data))
              (new-task-name (alist-get 'name data)))
          (message "Task '%s' created successfully (ID: %s)" new-task-name new-task-id)
          ;; Add the new task to our local task list
          (setq org-clockify-tasks 
                (append org-clockify-tasks 
                        (list (list :id new-task-id
                                   :name new-task-name
                                   :project-id project-id))))
          ;; Ask if user wants to set this as the current task
          (when (y-or-n-p (format "Set '%s' as the current task for this heading? " new-task-name))
            (org-set-property "org-clockify-task-name" new-task-name)
            (org-set-property "org-clockify-task-id" new-task-id)
            (message "Task '%s' set as current task" new-task-name)
            ;; Calculate and update task estimate if effort estimates are present
            (let* ((total-effort-minutes (org-clockify--calculate-total-effort))
                   (estimate-iso8601 (when total-effort-minutes 
                                     (org-clockify--minutes-to-iso8601 total-effort-minutes))))
              (message "Debug - Create task: Total effort minutes: %s" total-effort-minutes)
              (message "Debug - Create task: ISO8601 estimate: %s" estimate-iso8601)
              (when estimate-iso8601
                (message "Found effort estimates totaling %d minutes (%s)" 
                        total-effort-minutes estimate-iso8601)
                (org-clockify-update-task-estimate new-task-id estimate-iso8601)))))))
     (cl-function
      (lambda (&key error-thrown response &allow-other-keys)
        (let ((status-code (and response (request-response-status-code response)))
              (response-data (and response (request-response-data response))))
          (message "Failed to create task '%s': HTTP %s - %s\nResponse: %s"
                  task-name
                  (or status-code "unknown")
                  error-thrown
                  (or response-data "no response data"))
          (message "Debug - Workspace ID: %s, Project ID: %s, Task name: %s"
                  org-clockify-workspace-id
                  project-id
                  task-name)))))))

(defun org-clockify-update-task-estimate (task-id estimate-iso8601)
  "Update the estimate for a Clockify task using ISO 8601 duration format."
  (let ((project-id (org-clockify-get-project-id)))
    (unless project-id
      (error "No project set for this heading"))
    (unless org-clockify-workspace-id
      (error "No workspace set"))
    (unless (and estimate-iso8601 (not (string-empty-p estimate-iso8601)))
      (error "Estimate is empty or invalid: %s" estimate-iso8601))
    (message "Fetching current task data...")
    ;; First get the current task data
    (org-clockify--make-get-request
     (format "workspaces/%s/projects/%s/tasks/%s" org-clockify-workspace-id project-id task-id)
     nil
     (cl-function 
      (lambda (&key data &allow-other-keys)
        (message "Current task data retrieved, updating estimate...")
        (message "Debug - Original task data: %s" (json-encode data))
        ;; Update the task with current data plus new estimate
        (let ((updated-task (copy-sequence data)))
          ;; Remove existing estimate if present
          (setq updated-task (assq-delete-all 'estimate updated-task))
          ;; Add new estimate
          (push (cons 'estimate estimate-iso8601) updated-task)
          (message "Debug - Updated task data: %s" (json-encode updated-task))
          (org-clockify--make-put-request
           (format "workspaces/%s/projects/%s/tasks/%s" org-clockify-workspace-id project-id task-id)
           (json-encode updated-task)
           (cl-function 
            (lambda (&key data &allow-other-keys)
              (message "Task estimate updated successfully to %s" estimate-iso8601)))
           (cl-function
            (lambda (&key error-thrown response &allow-other-keys)
              (let ((status-code (and response (request-response-status-code response)))
                    (response-data (and response (request-response-data response))))
                (message "Failed to update task: HTTP %s - %s\nResponse: %s"
                        (or status-code "unknown")
                        error-thrown
                        (or response-data "no response data")))))))))
     (cl-function
      (lambda (&key error-thrown response &allow-other-keys)
        (let ((status-code (and response (request-response-status-code response)))
              (response-data (and response (request-response-data response))))
          (message "Failed to fetch task data: HTTP %s - %s\nResponse: %s"
                  (or status-code "unknown")
                  error-thrown
                  (or response-data "no response data"))
          (message "Debug - Workspace ID: %s, Project ID: %s, Task ID: %s"
                  org-clockify-workspace-id
                  project-id
                  task-id)))))))

(defun org-clockify-update-current-task-estimate ()
  "Update the estimate for the current task based on org-mode effort estimates.
Calculates total effort from current heading and all children."
  (interactive)
  (let ((task-id (org-clockify-get-task-id)))
    (unless task-id
      (error "No task set for this heading. Use `org-clockify-set-task' first"))
    (let* ((total-effort-minutes (org-clockify--calculate-total-effort))
           (estimate-iso8601 (when total-effort-minutes 
                             (org-clockify--minutes-to-iso8601 total-effort-minutes))))
      (message "Debug - Total effort minutes: %s" total-effort-minutes)
      (message "Debug - ISO8601 estimate: %s" estimate-iso8601)
      (if estimate-iso8601
          (progn
            (message "Found effort estimates totaling %d minutes (%s)" 
                    total-effort-minutes estimate-iso8601)
            (org-clockify-update-task-estimate task-id estimate-iso8601))
        (message "No effort estimates found in current heading or children")))))

(defun org-clockify--find-parent-with-task-id ()
  "Find the nearest parent heading that has an org-clockify-task-id property.
Returns the position of that heading, or nil if not found."
  (save-excursion
    (let ((found nil)
          (start-pos (point)))
      ;; Check current heading first
      (when (org-clockify-get-task-id)
        (setq found (point)))
      ;; Search up the hierarchy
      (while (and (not found) (org-up-heading-safe))
        (when (org-clockify-get-task-id)
          (setq found (point))))
      found)))

(defun org-clockify--auto-update-task-estimate (&optional marker)
  "Automatically update task estimate if auto-update is enabled and parent with task-id exists.
MARKER is where the Effort change happened; the idle timer may fire with an
unrelated buffer current (minibuffer, temp buffer), so run there instead."
  (when (and org-clockify-auto-update-estimates
             (or (null marker)
                 (and (markerp marker) (marker-buffer marker)
                      (buffer-live-p (marker-buffer marker)))))
    (with-current-buffer (if marker (marker-buffer marker) (current-buffer))
      (when (derived-mode-p 'org-mode)
        (save-excursion
          (when marker (goto-char marker))
          (let ((task-heading-pos (org-clockify--find-parent-with-task-id)))
            (when task-heading-pos
              (goto-char task-heading-pos)
              (message "Auto-updating task estimate for heading: %s" (org-get-heading t t t t))
              (condition-case err
                  (org-clockify-update-current-task-estimate)
                (error (message "Failed to auto-update task estimate: %s" (error-message-string err)))))))))
    (when (markerp marker) (set-marker marker nil))))

(defun org-clockify--effort-changed-advice (orig-fun property value)
  "Advice function to detect when Effort property is changed."
  (let ((result (funcall orig-fun property value)))
    (when (and org-clockify-mode 
               (string= property "Effort")
               org-clockify-auto-update-estimates)
             (run-with-idle-timer 0.5 nil #'org-clockify--auto-update-task-estimate
                                  (and (derived-mode-p 'org-mode) (point-marker))))
     result))

(defun org-clockify-toggle-auto-update-estimates ()
  "Toggle automatic updating of task estimates when effort properties change."
  (interactive)
  (setq org-clockify-auto-update-estimates (not org-clockify-auto-update-estimates))
  (message "Clockify auto-update estimates: %s" 
           (if org-clockify-auto-update-estimates "ENABLED" "DISABLED")))

(defvar org-clockify-time-entry-start 0
  "The exact Unix timestamp of the last time entry start.")

(defvar org-clockify-time-entry-end 0
  "The exact Unix timestamp of the last time entry end.
At the beginning it is set up to be earlier than anything.")

(defvar org-clockify-current-time-entry-id nil
  "The ID of the currently running time entry in Clockify.")

(defvar org-clockify--clock-out-in-progress nil
  "Re-entrancy guard: non-nil while `org-clockify-clock-end' is running.
Prevents a second invocation from being triggered by event processing
during async request callbacks or any other hook re-entry.")

(defun org-clockify--format-time (&optional unix-time local)
  "Format UNIX-TIME in UTC (or local if LOCAL is non-nil) as ISO-8601."
  (format-time-string "%Y-%m-%dT%H:%M:%SZ"
		      (seconds-to-time unix-time)
		      (not local)))

(defun org-clockify--format-time-human (&optional unix-time)
  "Format UNIX-TIME for displaying."
  (format-time-string "%H:%M:%S" (seconds-to-time unix-time)))

(defun org-clockify-get-project-id ()
  "Get the project id from the properties of the current headline."
  (org-entry-get-with-inheritance "org-clockify-project-id"))

(defun org-clockify-get-task-id ()
  "Get the task id from the properties of the current headline."
  (org-entry-get-with-inheritance "org-clockify-task-id"))

(defun org-clockify-get-task-name ()
  "Get the task name from the properties of the current headline."
  (org-entry-get-with-inheritance "org-clockify-task-name"))

(defun org-clockify-get-description ()
  "Get the description, that is, the current headline."
  (substring-no-properties (org-get-heading t t t t)))

(defun org-clockify-get-default-project-id ()
  "Get the project ID for the default project name.
Returns the project ID if found, or nil if not found or no default project name set."
  (when (and org-clockify-default-project-name 
             (not (string-empty-p org-clockify-default-project-name)))
    (let ((project (seq-find (lambda (project-data)
                               (string= (plist-get project-data :name)
                                        org-clockify-default-project-name))
                             org-clockify-projects)))
      (when project
        (plist-get project :id)))))

(defun org-clockify--effort-to-minutes (effort-str)
  "Convert org-mode effort string to minutes.
Handles formats like '1:30', '2:00', '0:45', etc."
  (if (and effort-str (string-match "\\([0-9]+\\):\\([0-9]+\\)" effort-str))
      (let ((hours (string-to-number (match-string 1 effort-str)))
            (minutes (string-to-number (match-string 2 effort-str))))
        (+ (* hours 60) minutes))
    (progn
      (message "Debug - Could not parse effort string: '%s'" effort-str)
      0)))

(defun org-clockify--minutes-to-iso8601 (minutes)
  "Convert minutes to ISO 8601 duration format (e.g., PT1H30M).
If minutes is 0, return nil."
  (message "Debug - Converting %s minutes to ISO8601" minutes)
  (when (and minutes (> minutes 0))
    (let ((hours (/ minutes 60))
          (mins (% minutes 60)))
      (let ((result (cond
                     ((and (> hours 0) (> mins 0))
                      (format "PT%dH%dM" hours mins))
                     ((> hours 0)
                      (format "PT%dH" hours))
                     ((> mins 0)
                      (format "PT%dM" mins))
                     (t nil))))
        (message "Debug - ISO8601 result: %s" result)
        result))))

(defun org-clockify--calculate-total-effort ()
  "Calculate total effort estimate for current heading and all its children.
Returns total minutes, or nil if no effort estimates found."
  (save-excursion
    (let ((total-minutes 0)
          (current-pos (point))
          (current-level (org-current-level))
          (efforts-found '()))
      
      ;; Use org-map-entries to get all headings in the tree
      (org-map-entries
       (lambda ()
         (let ((heading-level (org-current-level))
               (heading-pos (point))
               (effort (org-entry-get (point) "Effort")))
           (when effort
             (let ((minutes (org-clockify--effort-to-minutes effort))
                   (heading-title (org-get-heading t t t t))
                   (heading-type (cond
                                 ((= heading-pos current-pos) "Current heading")
                                 ((> heading-level current-level) "Child heading")
                                 (t "Parent heading"))))
               (setq total-minutes (+ total-minutes minutes))
               (push (format "%s '%s': %s (%d min)" 
                            heading-type heading-title effort minutes) efforts-found)))))
       nil 'tree)
      
      (message "Debug - Efforts found: %s" (reverse efforts-found))
      (message "Debug - Total minutes calculated: %d" total-minutes)
      
      (if (> total-minutes 0) total-minutes nil))))

(defun time-to-unix (&optional time)
  "Convert TIME to an integer number of seconds since epoch."
  (floor (time-to-seconds time)))

(defun org-clockify-clock-start ()
  "Start a time entry in Clockify and store the current time."
  (setq org-clockify-time-entry-start (time-to-unix))
  ;; Save a marker to the heading being clocked for annotation at clock-out
  (setq org-clockify--clock-heading-marker
        (save-excursion
          (org-back-to-heading t)
          (point-marker)))
  (let ((project-id (org-clockify-get-project-id))
        (task-id (org-clockify-get-task-id))
        (task-name (org-clockify-get-task-name))
        (description (org-clockify-get-description)))
    ;; Feature 8: Auto-create task if enabled and missing
    (when (and org-clockify-auto-create-tasks
               project-id
               (not task-id))
      (message "Auto-creating Clockify task '%s'..." description)
      (org-clockify--make-post-request
       (format "workspaces/%s/projects/%s/tasks" org-clockify-workspace-id project-id)
       (json-encode `(("name" . ,description)))
       (cl-function
        (lambda (&key data &allow-other-keys)
          (let ((new-id (alist-get 'id data)))
            (setq task-id new-id)
            (org-set-property "org-clockify-task-id" new-id)
            (org-set-property "org-clockify-task-name" (alist-get 'name data))
            (message "Auto-created task (ID: %s)" new-id))))
       (cl-function
        (lambda (&key error-thrown &allow-other-keys)
          (message "Failed to auto-create task: %s" error-thrown)))
       nil t)) ;; sync
    (org-clockify-start-time-entry
     :start-unix org-clockify-time-entry-start
     :description description
     :project-id project-id
     :task-id task-id)
    (unless project-id
      (message "Note: Using default project (no project set for this heading)"))
    (when task-name
      (message "Clockify: Starting timer for task: %s" task-name))
    ;; Feature 3: Start modeline timer
    (org-clockify--start-modeline-timer)))

(defun org-clockify-clock-cancel ()
  "Cancel the current time entry by deleting it from Clockify."
  (when org-clockify-current-time-entry-id
    (let ((entry-id org-clockify-current-time-entry-id))
      (message "Deleting Clockify time entry %s..." entry-id)
      (org-clockify--make-delete-request
       (format "workspaces/%s/time-entries/%s" org-clockify-workspace-id entry-id)
       (cl-function (lambda (&rest _)
                      (message "Clockify time entry %s deleted (cancelled)" entry-id)))
       (cl-function
        (lambda (&key error-thrown response &allow-other-keys)
          (let ((status-code (and response (request-response-status-code response))))
            (message "Failed to delete Clockify entry %s: HTTP %s - %s"
                    entry-id (or status-code "unknown") error-thrown)))))))
  (setq org-clockify-time-entry-start 0)
  (setq org-clockify-current-time-entry-id nil)
  (org-clockify--stop-modeline-timer))

(defun org-clockify--annotate-last-clock-line (entry-id &optional server-start-unix server-end-unix)
  "Record ENTRY-ID as a sub-line below the most recent unannotated CLOCK line.
Uses `org-clockify--clock-heading-marker' to navigate to the correct heading.
The ID is written as \"  clockify:<id>\" on the line immediately after the
CLOCK line — org-mode ignores plain-text lines inside LOGBOOK so clock-sum
and the modeline are not affected.

If SERVER-START-UNIX and SERVER-END-UNIX are provided, update the CLOCK line
timestamps before annotating it."
  (when (and entry-id org-clockify--clock-heading-marker
             (marker-buffer org-clockify--clock-heading-marker))
    (with-current-buffer (marker-buffer org-clockify--clock-heading-marker)
      (save-excursion
        (goto-char org-clockify--clock-heading-marker)
        (let ((end (save-excursion (org-end-of-subtree t t) (point)))
              (found nil))
          ;; Find the first CLOCK line whose next line is not a clockify sub-line
          (while (and (not found) (re-search-forward org-clock-line-re end t))
            (let* ((clock-line-pos (line-beginning-position))
                   (next-line (progn (forward-line 1)
                                     (buffer-substring-no-properties
                                      (line-beginning-position) (line-end-position)))))
              (unless (string-match-p "^[ \t]*clockify:" next-line)
                (setq found clock-line-pos))))
          (when found
            (when (and server-start-unix server-end-unix)
              (org-clockify--update-clock-times (current-buffer) found server-start-unix server-end-unix))
            (goto-char found)
            (org-clockify--annotate-clock-line entry-id)
            (message "Recorded clockify:%s below CLOCK line%s" 
                     entry-id
                     (if server-end-unix " (and adjusted time to match server)" ""))))))))


(defun org-clockify-clock-end ()
  "Stop the running time entry in Clockify.

Uses a re-entrancy guard (`org-clockify--clock-out-in-progress') to prevent
a second invocation from firing during event processing inside the hook.
The PATCH stop-timer request is made asynchronously; the CLOCK-line
annotation happens in the success callback so it never blocks the hook."
  ;; Re-entrancy guard: bail out immediately if we're already inside
  (unless org-clockify--clock-out-in-progress
    (setq org-clockify--clock-out-in-progress t)
    (unwind-protect
        (let ((end-time (time-to-unix))
              (saved-entry-id org-clockify-current-time-entry-id))
          (cond
           ;; Normal case: we have a running timer ID from clock-in
           ((and org-clockify-current-time-entry-id
                 (not (zerop org-clockify-time-entry-start)))
            (message "Checking server status for Clockify timer (ID: %s)..." org-clockify-current-time-entry-id)
            ;; Clear state immediately so any re-entry sees no running timer
            (setq org-clockify-current-time-entry-id nil)
            (setq org-clockify-time-entry-start 0)
            (org-clockify--stop-modeline-timer)
            ;; Reset the guard before firing async request so the callback can run freely.
            (setq org-clockify--clock-out-in-progress nil)
            
            ;; Async GET to check if the timer is already stopped on the server
            (org-clockify--make-async-get-request
             (format "workspaces/%s/time-entries/%s" org-clockify-workspace-id saved-entry-id)
             nil
             (cl-function
              (lambda (&key data &allow-other-keys)
                (let* ((interval (alist-get 'timeInterval data))
                       (server-end-str (alist-get 'end interval)))
                  (if server-end-str
                      ;; Case A: Already stopped on server
                      (let ((server-end-unix (org-clockify--parse-utc-time server-end-str))
                            (server-start-unix (org-clockify--parse-utc-time (alist-get 'start interval))))
                        (message "Clockify timer was already stopped on server. Adjusting local clock time...")
                        (org-clockify--annotate-last-clock-line saved-entry-id server-start-unix server-end-unix))
                    ;; Case B: Still running on server, stop it normally
                    (org-clockify-stop-time-entry
                     end-time
                     (lambda ()
                       (org-clockify--annotate-last-clock-line saved-entry-id)))))))
             (cl-function
              (lambda (&key error-thrown &allow-other-keys)
                ;; Fallback: if GET fails, just attempt to stop it anyway
                (message "Warning: Failed to fetch timer status from server (%s). Stopping locally..." error-thrown)
                (org-clockify-stop-time-entry
                 end-time
                 (lambda ()
                   (org-clockify--annotate-last-clock-line saved-entry-id)))))))
           ;; Something went wrong - no timer ID or no start time
           (t
            (message "Warning: No running Clockify timer to stop (ID: %s, start: %s)"
                     (or org-clockify-current-time-entry-id "nil")
                     org-clockify-time-entry-start)
            (setq org-clockify-current-time-entry-id nil)
            (setq org-clockify-time-entry-start 0))))
      ;; unwind-protect: ensure guard is cleared even on error
      (setq org-clockify--clock-out-in-progress nil))))

(cl-defun org-clockify-submit-time-entry (&key start-unix end-unix description project-id task-id)
  "Submit a time entry to Clockify.
Store the time of the end of the entry in `org-clockify-time-entry-end'."
  (let* ((duration (- end-unix start-unix))
	 ;; Use default project ID if none provided
	 (effective-project-id (or project-id (org-clockify-get-default-project-id)))
	 (message (format "submitting Clockify time entry \"%s\" (%s - from %s to %s)..."
			  description
			  (format-seconds "%hh %mm %z%ss" duration)
			  (org-clockify--format-time-human start-unix)
			  (org-clockify--format-time-human end-unix)))
         (payload `(("start" . ,(org-clockify--format-time start-unix))
                    ("end" . ,(org-clockify--format-time end-unix))
                    ("description" . ,description)
                    ("projectId" . ,effective-project-id))))
    ;; Add taskId to payload if provided
    (when task-id
      (setq payload (append payload `(("taskId" . ,task-id)))))
    ;; Feature 2: Add tags
    (let ((tag-ids (org-clockify--resolve-tag-ids)))
      (when tag-ids
        (setq payload (append payload `(("tagIds" . ,(vconcat tag-ids)))))))
    ;; Feature 5: Add billable
    (let ((billable (org-clockify-get-billable)))
      (setq payload (append payload `(("billable" . ,billable)))))
    (message message)
    (setq org-clockify-time-entry-end end-unix)
    (org-clockify--make-post-request
     (format "workspaces/%s/time-entries" org-clockify-workspace-id)
     (json-encode payload)
     (cl-function (lambda (&rest _)
		    (message (format "%sdone" message))))
     (cl-function
      (lambda (&key error-thrown &allow-other-keys)
	(message (format "%serror: %s" message error-thrown)))))))

(defun org-clockify-submit-time-entry-at-point ()
  "Submit the clock entry at point to Clockify.
Store the time of the end of the entry in `org-clockify-time-entry-end'."
  (interactive)
  (let ((element (org-element-at-point)))
    (if (eq (org-element-type element) 'clock)
	(let* ((heading (org-clockify-get-description))
	       (project-id (org-clockify-get-project-id))
	       (task-id (org-clockify-get-task-id))
	       (timestamp (org-element-property :value element))
	       (year-start (org-element-property :year-start timestamp))
	       (month-start (org-element-property :month-start timestamp))
	       (day-start (org-element-property :day-start timestamp))
	       (hour-start (org-element-property :hour-start timestamp))
	       (minute-start (org-element-property :minute-start timestamp))
	       (year-end (org-element-property :year-end timestamp))
	       (month-end (org-element-property :month-end timestamp))
	       (day-end (org-element-property :day-end timestamp))
	       (hour-end (org-element-property :hour-end timestamp))
	       (minute-end (org-element-property :minute-end timestamp))
	       (start-time (encode-time
			    0
			    minute-start
			    hour-start
			    day-start
			    month-start
			    year-start))
	       (stop-time (encode-time
			   0
			   minute-end
			   hour-end
			   day-end
			   month-end
			   year-end)))
	  (org-clockify-submit-time-entry :start-unix (time-to-unix start-time)
					  :end-unix (time-to-unix stop-time)
					  :description heading
					  :project-id project-id
					  :task-id task-id))
      (error "No clock at point"))))

(define-minor-mode org-clockify-mode
  "Toggle a (global) minor mode for Org/Clockify integration.
When on, clocking out is automatically submitted to Clockify."
  :init-value nil
  :global t
  :lighter (:eval (if (not (zerop org-clockify-time-entry-start))
                      org-clockify--modeline-string
                    " 🕓"))
  (if org-clockify-mode
      (progn
	(add-hook 'org-clock-in-hook #'org-clockify-clock-start)
	(add-hook 'org-clock-out-hook #'org-clockify-clock-end)
	(add-hook 'org-clock-cancel-hook #'org-clockify-clock-cancel)
	;; Enable auto-update of task estimates when effort changes
	(advice-add 'org-set-property :around #'org-clockify--effort-changed-advice)
	;; Feature 4: Auto-sync on enable
	(when (and org-clockify-auto-sync org-clockify-workspace-id)
	  (org-clockify--load-cached 'user 'org-clockify-user-id
				     #'org-clockify-fetch-user-id)
	  (org-clockify--load-cached 'projects 'org-clockify-projects
				     #'org-clockify-get-projects)
	  (org-clockify--load-cached 'tags 'org-clockify-tags
				     #'org-clockify-get-tags)))
    (remove-hook 'org-clock-in-hook #'org-clockify-clock-start)
    (remove-hook 'org-clock-out-hook #'org-clockify-clock-end)
    (remove-hook 'org-clock-cancel-hook #'org-clockify-clock-cancel)
    ;; Disable auto-update advice
    (advice-remove 'org-set-property #'org-clockify--effort-changed-advice)
    ;; Stop modeline timer if running
    (org-clockify--stop-modeline-timer)))

(cl-defun org-clockify-start-time-entry (&key start-unix description project-id task-id)
  "Start a time entry in Clockify asynchronously and store the returned ID."
  (let* ((effective-project-id (or project-id (org-clockify-get-default-project-id)))
         (msg (format "starting Clockify time entry \"%s\" at %s..."
                      description
                      (org-clockify--format-time-human start-unix)))
         (payload `(("start" . ,(org-clockify--format-time start-unix))
                    ("description" . ,description)
                    ("projectId" . ,effective-project-id))))
    ;; Add taskId to payload if provided
    (when task-id
      (setq payload (append payload `(("taskId" . ,task-id)))))
    ;; Feature 2: Add tags
    (let ((tag-ids (org-clockify--resolve-tag-ids)))
      (when tag-ids
        (setq payload (append payload `(("tagIds" . ,(vconcat tag-ids)))))))
    ;; Feature 5: Add billable
    (let ((billable (org-clockify-get-billable)))
      (setq payload (append payload `(("billable" . ,billable)))))
    (message msg)
    ;; Async POST — Emacs stays responsive; entry ID is captured in callback
    (org-clockify--make-post-request
     (format "workspaces/%s/time-entries" org-clockify-workspace-id)
     (json-encode payload)
     (cl-function (lambda (&key data &allow-other-keys)
                    (setq org-clockify-current-time-entry-id (alist-get 'id data))
                    (message (format "%sdone (ID: %s)" msg org-clockify-current-time-entry-id))))
     (cl-function
      (lambda (&key error-thrown response &allow-other-keys)
        (let ((status-code (and response (request-response-status-code response)))
              (response-data (and response (request-response-data response))))
          (message (format "%serror: HTTP %s - %s\nResponse: %s" 
                          msg 
                          (or status-code "unknown") 
                          error-thrown
                          (or response-data "no response data"))))))
     nil  ;; timeout (use default)
     nil  ;; SYNC = nil (async)
     )))

(defun org-clockify-stop-time-entry (end-unix &optional on-success)
  "Stop the currently running time entry using the PATCH stop-timer endpoint.
Uses PATCH /workspaces/{wid}/user/{uid}/time-entries with just the end time.
The request is made asynchronously. ON-SUCCESS, if provided, is called
\(with no arguments) after a successful response.
Retries once on transient failure."
  (if (null org-clockify-user-id)
      (progn
        (message "Clockify: user-id not set, cannot stop timer. Run `org-clockify-fetch-user-id' first.")
        ;; Still annotate so we don't lose the association
        (when on-success (funcall on-success)))
    (let* ((msg (format "stopping Clockify timer at %s..."
                        (org-clockify--format-time-human end-unix)))
           (payload (json-encode `(("end" . ,(org-clockify--format-time end-unix)))))
           (endpoint (format "workspaces/%s/user/%s/time-entries"
                             org-clockify-workspace-id org-clockify-user-id)))
      (message msg)
      (org-clockify--make-patch-request
       endpoint
       payload
       (cl-function (lambda (&rest _)
                      (message (format "%sdone" msg))
                      (when on-success (funcall on-success))))
       (cl-function
        (lambda (&key error-thrown response &allow-other-keys)
          (let ((status-code (and response (request-response-status-code response))))
            (message (format "%sfailed (HTTP %s - %s). Retrying once..."
                             msg (or status-code "?") error-thrown))
            ;; Single retry after 1 second
            (run-with-timer
             1.0 nil
             (lambda ()
               (org-clockify--make-patch-request
                endpoint payload
                (cl-function (lambda (&rest _)
                               (message (format "%sdone (retry succeeded)" msg))
                               (when on-success (funcall on-success))))
                (cl-function
                 (lambda (&key error-thrown response &allow-other-keys)
                   (let ((sc (and response (request-response-status-code response))))  
                     (message "Clockify: STOP FAILED after retry: HTTP %s - %s. Entry may still be running on server."
                              (or sc "?") error-thrown))
                   ;; Annotate anyway so the CLOCK line at least has the ID
                   (when on-success (funcall on-success))))))))))
       nil nil))))

(defun org-clockify-debug-state ()
  "Debug function to show current org-clockify state."
  (interactive)
  (message "=== Org-Clockify Debug Info ===")
  (message "Workspace ID: %s" (or org-clockify-workspace-id "NOT SET"))
  (message "User ID: %s" (or org-clockify-user-id "NOT SET"))
  (message "Current time entry ID: %s" (or org-clockify-current-time-entry-id "NONE"))
  (message "Time entry start: %s (%s)" 
           org-clockify-time-entry-start
           (if (zerop org-clockify-time-entry-start)
               "NOT STARTED"
             (org-clockify--format-time-human org-clockify-time-entry-start)))
  (message "Project ID (current heading): %s" (or (org-clockify-get-project-id) "NOT SET"))
  (message "Task ID (current heading): %s" (or (org-clockify-get-task-id) "NOT SET"))
  (message "Task name (current heading): %s" (or (org-clockify-get-task-name) "NOT SET"))
  (message "Description (current heading): %s" (or (org-clockify-get-description) "NOT SET"))
  (let* ((total-effort-minutes (org-clockify--calculate-total-effort))
         (estimate-iso8601 (when total-effort-minutes 
                           (org-clockify--minutes-to-iso8601 total-effort-minutes))))
    (message "Total effort estimate: %s minutes (%s)" 
            (or total-effort-minutes "NONE") 
            (or estimate-iso8601 "NONE")))
  (message "API Key configured: %s" (if (string= org-clockify-api-key "Fill this in your init.el") "NO" "YES"))
  (message "Auto-update estimates: %s" (if org-clockify-auto-update-estimates "ENABLED" "DISABLED"))
  (message "Default project name: %s" (or org-clockify-default-project-name "NOT SET"))
  (message "Default project ID: %s" (or (org-clockify-get-default-project-id) "NOT FOUND"))
  (message "==========================="))

(defun org-clockify-ensure-setup ()
  "Ensure workspace and project are properly configured."
  (interactive)
  (cond
   ((not org-clockify-workspace-id)
    (message "Workspace not set. Please set a workspace first.")
    (org-clockify-set-workspace)
    nil)
   ((not (org-clockify-get-project-id))
    (message "No project set for this heading.")
    (org-clockify-set-project)
    nil)
   (t t)))


;; ============================================================
;; Feature 3: Modeline Timer
;; ============================================================

(defun org-clockify--format-duration (seconds)
  "Format SECONDS as a human-readable duration string like 1h 23m."
  (let* ((total-min (/ seconds 60))
         (hours (/ total-min 60))
         (mins (% total-min 60)))
    (cond
     ((and (> hours 0) (> mins 0)) (format "%dh %dm" hours mins))
     ((> hours 0) (format "%dh" hours))
     (t (format "%dm" mins)))))

(defun org-clockify--update-modeline ()
  "Update the modeline string with elapsed time."
  (if (not (zerop org-clockify-time-entry-start))
      (let ((elapsed (- (time-to-unix) org-clockify-time-entry-start)))
        (setq org-clockify--modeline-string
              (format " 🕓 %s" (org-clockify--format-duration elapsed)))
        (force-mode-line-update t))
    (org-clockify--stop-modeline-timer)))

(defun org-clockify--start-modeline-timer ()
  "Start the modeline update timer."
  (org-clockify--stop-modeline-timer)
  (org-clockify--update-modeline)
  (setq org-clockify--modeline-timer
        (run-with-timer 30 30 #'org-clockify--update-modeline)))

(defun org-clockify--stop-modeline-timer ()
  "Stop the modeline update timer and clear the display."
  (when org-clockify--modeline-timer
    (cancel-timer org-clockify--modeline-timer)
    (setq org-clockify--modeline-timer nil))
  (setq org-clockify--modeline-string "")
  (force-mode-line-update t))

;; ============================================================
;; Feature 5: Billable Toggle
;; ============================================================

(defun org-clockify-get-billable ()
  "Get billable status from the org-clockify-billable property.
Returns t if property is set to \"t\" or \"yes\", nil otherwise."
  (let ((val (org-entry-get-with-inheritance "org-clockify-billable")))
    (and val (member (downcase val) '("t" "yes" "true")))))

;; ============================================================
;; Feature 6: Retry with Backoff
;; ============================================================

(defun org-clockify--retriable-error-p (status-code)
  "Return non-nil if STATUS-CODE indicates a retriable error."
  (and status-code
       (or (= status-code 429)
           (>= status-code 500))))

(defun org-clockify--with-retry (fn &rest args)
  "Call FN with ARGS, retrying on transient failures.
Retries up to `org-clockify-max-retries' times with exponential backoff.
FN should be a synchronous request function that returns a response object."
  (let ((attempt 0)
        (result nil)
        (success nil))
    (while (and (not success) (<= attempt org-clockify-max-retries))
      (when (> attempt 0)
        (let ((delay (* org-clockify-retry-delay (expt 2 (1- attempt)))))
          (message "Clockify: Retry %d/%d in %.1fs..." attempt org-clockify-max-retries delay)
          (sleep-for delay)))
      (setq result (apply fn args))
      (let ((status-code (and result (request-response-status-code result))))
        (if (org-clockify--retriable-error-p status-code)
            (progn
              (message "Clockify: Got HTTP %d, will retry..." status-code)
              (setq attempt (1+ attempt)))
          (setq success t))))
    result))

;; ============================================================
;; Feature 1: Time Reports in Org Buffer
;; ============================================================

(defun org-clockify--period-boundaries (period)
  "Return (start-unix . end-unix) for PERIOD.
PERIOD is one of: today, week, month."
  (let* ((now (current-time))
         (decoded (decode-time now))
         (year (nth 5 decoded))
         (month (nth 4 decoded))
         (day (nth 3 decoded))
         (dow (nth 6 decoded)))
    (pcase period
      ('today
       (cons (time-to-unix (encode-time 0 0 0 day month year))
             (time-to-unix now)))
      ('week
       (let ((week-start-day (- day dow)))
         (cons (time-to-unix (encode-time 0 0 0 week-start-day month year))
               (time-to-unix now))))
      ('month
       (cons (time-to-unix (encode-time 0 0 0 1 month year))
             (time-to-unix now)))
      (_ (error "Unknown period: %s" period)))))

(defun org-clockify--fetch-time-entries (start-utc end-utc)
  "Fetch time entries between START-UTC and END-UTC strings.
Returns the data from the API response."
  (unless (and org-clockify-workspace-id org-clockify-user-id)
    (error "Workspace or user ID not set"))
  (let ((result-data nil))
    (org-clockify--make-get-request
     (format "workspaces/%s/user/%s/time-entries"
             org-clockify-workspace-id org-clockify-user-id)
     `(("start" . ,start-utc)
       ("end" . ,end-utc)
       ("page-size" . "500"))
     (cl-function (lambda (&key data &allow-other-keys)
                    (setq result-data data)))
     (cl-function (lambda (&key error-thrown &allow-other-keys)
                    (message "Failed to fetch entries: %s" error-thrown))))
    result-data))

(defun org-clockify--project-name-by-id (project-id)
  "Look up project name by PROJECT-ID from cached projects."
  (if project-id
      (let ((proj (seq-find (lambda (p) (string= (plist-get p :id) project-id))
                            org-clockify-projects)))
        (or (and proj (plist-get proj :name)) "(unknown project)"))
    "(no project)"))

(defvar org-clockify--task-name-cache (make-hash-table :test 'equal)
  "Cache mapping task-id to task-name, populated lazily.")

(defun org-clockify--task-name-by-id (task-id project-id)
  "Look up task name by TASK-ID under PROJECT-ID.
Uses a cache; fetches from the API on cache miss."
  (if (or (null task-id) (string= task-id ""))
      "(no task)"
    (let ((cached (gethash task-id org-clockify--task-name-cache)))
      (if cached
          cached
        ;; Fetch all tasks for the project and cache them
        (when project-id
          (org-clockify--make-get-request
           (format "workspaces/%s/projects/%s/tasks"
                   org-clockify-workspace-id project-id)
           '(("page-size" . "999"))
           (cl-function
            (lambda (&key data &allow-other-keys)
              (seq-doseq (task data)
                (puthash (alist-get 'id task)
                         (alist-get 'name task)
                         org-clockify--task-name-cache))))
           (cl-function
            (lambda (&key error-thrown &allow-other-keys)
              (message "Failed to fetch tasks for project %s: %s"
                       project-id error-thrown)))))
        (or (gethash task-id org-clockify--task-name-cache)
            "(unknown task)")))))

(defcustom org-clockify-report-group-by 'task
  "How to group entries in `org-clockify-report'.
`project' groups only by project (flat list of entries).
`task' groups by project, then by task within each project."
  :type '(choice (const :tag "By project only" project)
                 (const :tag "By project and task" task))
  :group 'org-clockify)

(defun org-clockify-report (&optional period)
  "Display a time report for PERIOD (today, week, or month).
Interactively, prompts for the period.
Grouping is controlled by `org-clockify-report-group-by'."
  (interactive
   (list (intern (completing-read "Report period: " '("today" "week" "month") nil t))))
  (unless org-clockify-user-id (org-clockify-fetch-user-id))
  (let* ((period (or period 'today))
         (bounds (org-clockify--period-boundaries period))
         (start-utc (org-clockify--format-time (car bounds)))
         (end-utc (org-clockify--format-time (cdr bounds)))
         (entries (org-clockify--fetch-time-entries start-utc end-utc))
         (by-project (make-hash-table :test 'equal))
         (total-seconds 0))
    (if (not entries)
        (message "No entries found for %s" period)
      ;; Group entries by project
      (seq-doseq (entry entries)
        (let* ((pid (or (alist-get 'projectId entry) "none"))
               (tid (alist-get 'taskId entry))
               (start-str (alist-get 'start (alist-get 'timeInterval entry)))
               (end-str (alist-get 'end (alist-get 'timeInterval entry)))
               (start-time (and start-str (float-time (date-to-time start-str))))
               (end-time (and end-str (float-time (date-to-time end-str))))
               (duration (if (and start-time end-time)
                            (round (- end-time start-time))
                          0))
               (desc (or (alist-get 'description entry) "(no description)"))
               (existing (gethash pid by-project)))
          (setq total-seconds (+ total-seconds duration))
          (puthash pid
                   (cons (list :description desc :duration duration :task-id tid)
                         existing)
                   by-project)))
      ;; Build report buffer
      (with-current-buffer (get-buffer-create "*Clockify Report*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "=== Clockify Report: %s ===\n\n" (symbol-name period)))
          (if (eq org-clockify-report-group-by 'task)
              ;; ── Group by project → task ──
              (maphash
               (lambda (pid entries-list)
                 (let ((project-name (org-clockify--project-name-by-id pid))
                       (project-total 0)
                       (by-task (make-hash-table :test 'equal)))
                   ;; Sub-group entries by task-id
                   (dolist (e (nreverse entries-list))
                     (let* ((tid (or (plist-get e :task-id) "none"))
                            (existing-task (gethash tid by-task)))
                       (puthash tid (cons e existing-task) by-task)))
                   (insert (format "📁 %s\n" project-name))
                   (maphash
                    (lambda (tid task-entries)
                      (let ((task-name (if (string= tid "none")
                                           "(no task)"
                                         (org-clockify--task-name-by-id tid pid)))
                            (task-total 0))
                        (insert (format "   📌 %s\n" task-name))
                        (dolist (e (nreverse task-entries))
                          (let ((dur (plist-get e :duration)))
                            (setq task-total (+ task-total dur))
                            (insert (format "      %s  %s\n"
                                            (org-clockify--format-duration dur)
                                            (plist-get e :description)))))
                        (setq project-total (+ project-total task-total))
                        (insert (format "      ── Task total: %s\n"
                                        (org-clockify--format-duration task-total)))))
                    by-task)
                   (insert (format "   ── Project total: %s\n\n"
                                   (org-clockify--format-duration project-total)))))
               by-project)
            ;; ── Original flat grouping by project ──
            (maphash
             (lambda (pid entries-list)
               (let ((project-name (org-clockify--project-name-by-id pid))
                     (project-total 0))
                 (insert (format "📁 %s\n" project-name))
                 (dolist (e (nreverse entries-list))
                   (let ((dur (plist-get e :duration)))
                     (setq project-total (+ project-total dur))
                     (insert (format "   %s  %s\n"
                                     (org-clockify--format-duration dur)
                                     (plist-get e :description)))))
                 (insert (format "   ── Total: %s\n\n"
                                 (org-clockify--format-duration project-total)))))
             by-project))
          (insert (format "━━━━━━━━━━━━━━━━━━━━\nGrand Total: %s\n"
                          (org-clockify--format-duration total-seconds))))
        (goto-char (point-min))
        (special-mode)
        (display-buffer (current-buffer))))))

;; ============================================================
;; Feature 7: Recent Entries Viewer
;; ============================================================

(defvar org-clockify--recent-entries-data nil
  "Cached data for the recent entries buffer.")

(define-derived-mode org-clockify-recent-entries-mode tabulated-list-mode
  "Clockify Entries"
  "Major mode for viewing recent Clockify time entries."
  (setq tabulated-list-format
        [("Date" 12 t)
         ("Duration" 10 nil)
         ("Project" 20 t)
         ("Description" 40 t)
         ("Billable" 8 nil)])
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(define-key org-clockify-recent-entries-mode-map (kbd "d") #'org-clockify-delete-entry-at-point)
(define-key org-clockify-recent-entries-mode-map (kbd "g") #'org-clockify-recent-entries)
(define-key org-clockify-recent-entries-mode-map (kbd "q") #'quit-window)

(defun org-clockify-recent-entries ()
  "Display recent Clockify time entries in a tabulated list."
  (interactive)
  (unless org-clockify-user-id (org-clockify-fetch-user-id))
  (let ((entries nil))
    (org-clockify--make-get-request
     (format "workspaces/%s/user/%s/time-entries"
             org-clockify-workspace-id org-clockify-user-id)
     `(("page-size" . ,(number-to-string org-clockify-recent-entries-count)))
     (cl-function (lambda (&key data &allow-other-keys)
                    (setq entries data)))
     (cl-function (lambda (&key error-thrown &allow-other-keys)
                    (error "Failed to fetch entries: %s" error-thrown))))
    (setq org-clockify--recent-entries-data entries)
    (with-current-buffer (get-buffer-create "*Clockify Entries*")
      (org-clockify-recent-entries-mode)
      (setq tabulated-list-entries
            (mapcar
             (lambda (entry)
               (let* ((id (alist-get 'id entry))
                      (desc (or (alist-get 'description entry) ""))
                      (pid (alist-get 'projectId entry))
                      (proj-name (org-clockify--project-name-by-id pid))
                      (billable (if (eq (alist-get 'billable entry) t) "✓" ""))
                      (interval (alist-get 'timeInterval entry))
                      (start-str (alist-get 'start interval))
                      (end-str (alist-get 'end interval))
                      (date-str (if start-str
                                    (format-time-string "%Y-%m-%d" (date-to-time start-str))
                                  ""))
                      (duration (if (and start-str end-str)
                                   (org-clockify--format-duration
                                    (round (- (float-time (date-to-time end-str))
                                              (float-time (date-to-time start-str)))))
                                 "running")))
                 (list id (vector date-str duration proj-name desc billable))))
             entries))
      (tabulated-list-print t)
      (display-buffer (current-buffer)))))

(defun org-clockify-delete-entry-at-point ()
  "Delete the Clockify time entry at point."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id (error "No entry at point"))
    (when (yes-or-no-p (format "Delete Clockify entry %s?" id))
      (org-clockify--make-delete-request
       (format "workspaces/%s/time-entries/%s" org-clockify-workspace-id id)
       (cl-function (lambda (&rest _)
                      (message "Entry %s deleted" id)
                      (org-clockify-recent-entries)))
       (cl-function
        (lambda (&key error-thrown &allow-other-keys)
          (message "Failed to delete entry: %s" error-thrown)))))))

(defun org-clockify-delete-clock-line-at-point ()
  "Delete the CLOCK entry at point from both the org buffer and the Clockify server."
  (interactive)
  (save-excursion
    (beginning-of-line)
    (let (clock-line-pos id)
      ;; Determine if we are on the CLOCK line or the sub-line
      (cond
       ((looking-at "^[ \t]*CLOCK:")
        (setq clock-line-pos (point)))
       ((looking-at "^[ \t]*clockify:")
        (forward-line -1)
        (if (looking-at "^[ \t]*CLOCK:")
            (setq clock-line-pos (point))
          (user-error "Current line is a clockify ID sub-line but previous line is not a CLOCK line.")))
       (t
        (user-error "Point is not on a CLOCK line or its Clockify sub-line.")))

      (goto-char clock-line-pos)
      (let* ((line-str (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
        (setq id (org-clockify--parse-clock-entry-id line-str))
        (unless id
          (user-error "Current CLOCK line is not synced to Clockify (no ID found)"))
        (when (yes-or-no-p (format "Delete Clockify entry %s from both Org and Clockify? " id))
          ;; Find end of deletion (includes the sub-line)
          (let ((start clock-line-pos)
                (end (save-excursion
                       (forward-line 1) ; move to sub-line
                       (if (looking-at "^[ \t]*clockify:")
                           (progn (forward-line 1) (point)) ; delete sub-line too
                         (point))))) ; only delete CLOCK line if no sub-line
            ;; Delete local text
            (delete-region start end)
            ;; Make API request
            (org-clockify--make-delete-request
             (format "workspaces/%s/time-entries/%s" org-clockify-workspace-id id)
             (cl-function (lambda (&rest _)
                            (message "Successfully deleted local entry and Clockify entry %s." id)))
             (cl-function (lambda (&key error-thrown &allow-other-keys)
                            (message "Remote deletion failed for %s. Org entry was removed locally. API Error: %s" id error-thrown))))))))))

;; ============================================================
;; Feature 9: Bulk Submit LOGBOOK
;; ============================================================

(defun org-clockify-submit-logbook ()
  "Submit all completed CLOCK entries in the current heading's LOGBOOK to Clockify."
  (interactive)
  (let ((project-id (org-clockify-get-project-id))
        (task-id (org-clockify-get-task-id))
        (description (org-clockify-get-description))
        (count 0)
        (clock-entries '()))
    ;; Collect all clock entries under this heading
    (save-excursion
      (org-back-to-heading t)
      (let ((end (save-excursion (org-end-of-subtree t t) (point))))
        (while (re-search-forward org-clock-line-re end t)
          (let ((element (org-element-at-point)))
            (when (eq (org-element-type element) 'clock)
              (let ((timestamp (org-element-property :value element)))
                (when (and (org-element-property :year-end timestamp)
                           (org-element-property :hour-end timestamp))
                  (let* ((start-time (encode-time
                                     0
                                     (org-element-property :minute-start timestamp)
                                     (org-element-property :hour-start timestamp)
                                     (org-element-property :day-start timestamp)
                                     (org-element-property :month-start timestamp)
                                     (org-element-property :year-start timestamp)))
                         (end-time (encode-time
                                   0
                                   (org-element-property :minute-end timestamp)
                                   (org-element-property :hour-end timestamp)
                                   (org-element-property :day-end timestamp)
                                   (org-element-property :month-end timestamp)
                                   (org-element-property :year-end timestamp))))
                    (push (cons (time-to-unix start-time) (time-to-unix end-time))
                          clock-entries))))))))
    (setq clock-entries (nreverse clock-entries))
    (if (null clock-entries)
        (message "No completed CLOCK entries found")
      (dolist (entry clock-entries)
        (org-clockify-submit-time-entry
         :start-unix (car entry)
         :end-unix (cdr entry)
         :description description
         :project-id project-id
         :task-id task-id)
        (setq count (1+ count)))
      (message "Submitted %d CLOCK entries to Clockify" count)))))

;; ============================================================
;; Feature 10: Org-Capture Integration
;; ============================================================

(defun org-clockify-capture-set-project ()
  "Set Clockify project and task for latest captured heading.
Intended for use as an :after-finalize hook in org-capture-templates."
  (interactive)
  (when (and org-clockify-mode
             (buffer-file-name)
             (derived-mode-p 'org-mode))
    (save-excursion
      (goto-char (point-max))
      (org-back-to-heading t)
      (condition-case nil
          (progn
            (org-clockify-set-project)
            (when (yes-or-no-p "Also set a Clockify task?")
              (org-clockify-set-task)))
        (error nil)))))

;; ============================================================
;; Clockify ID storage as sub-lines below CLOCK entries
;; ============================================================
;;
;; Org-mode's clock parser only processes lines matching CLOCK: exactly.
;; Any trailing text on that line (e.g. ";; clockify:ID") causes
;; org-clock-sum to skip the entry, resetting the modeline to zero.
;;
;; Instead we write the ID on the line immediately below the CLOCK line:
;;
;;   CLOCK: [2026-04-01 Wed 13:50]--[2026-04-01 Wed 14:35] =>   0:45
;;     clockify:0123456789abcdef01234567
;;
;; Org ignores non-CLOCK plain-text lines inside LOGBOOK drawers, so
;; clock-sum and the modeline work correctly.

(defun org-clockify--parse-clock-entry-id (line)
  "Extract the Clockify entry ID for the CLOCK LINE string LINE.
Looks at the next buffer line to find a \"clockify:<id>\" sub-line.
Returns the ID string or nil."
  ;; Only act on actual CLOCK lines
  (when (string-match-p "^[ \t]*CLOCK:" line)
    (save-excursion
      (forward-line 1)
      (let ((next (buffer-substring-no-properties
                   (line-beginning-position) (line-end-position))))
        (when (string-match "^[ \t]*clockify:\\([a-zA-Z0-9]+\\)" next)
          (match-string 1 next))))))

(defun org-clockify--annotate-clock-line (entry-id)
  "Insert a \"  clockify:ENTRY-ID\" line below the CLOCK line at point.
Does nothing if the next line already contains this ID."
  (save-excursion
    (end-of-line)
    (let ((next-line (progn (forward-line 1)
                            (buffer-substring-no-properties
                             (line-beginning-position) (line-end-position)))))
      (unless (string-match-p (regexp-quote (format "clockify:%s" entry-id)) next-line)
        ;; Go back to end of CLOCK line and insert
        (forward-line -1)
        (end-of-line)
        (insert (format "\n  clockify:%s" entry-id))))))

(defun org-clockify--sync-files ()
  "Return the list of org files to use for sync."
  (or org-clockify-sync-files
      (and (boundp 'org-agenda-files) (org-agenda-files))
      (error "No sync files configured and no org-agenda-files found")))

(defun org-clockify--update-clock-times (buffer pos new-start-unix new-end-unix)
  "Update the CLOCK line at POS in BUFFER with new timestamps.
 POS should point to the beginning of the line (which may have leading whitespace)."
  (with-current-buffer buffer
    (save-excursion
      (goto-char pos)
      ;; Handle leading whitespace before CLOCK:
      (when (looking-at "\\s-*CLOCK: ")
        (let* ((clock-content-start (match-end 0))  ;; right after "CLOCK: "
               (start-time (format-time-string "[%Y-%m-%d %a %H:%M]" (seconds-to-time new-start-unix)))
               (end-time (format-time-string "[%Y-%m-%d %a %H:%M]" (seconds-to-time new-end-unix)))
               (duration-secs (- new-end-unix new-start-unix))
               (hours (/ duration-secs 3600))
               (mins (/ (% duration-secs 3600) 60)))
          (delete-region clock-content-start (line-end-position))
          (goto-char clock-content-start)
          (insert (format "%s--%s =>  %2d:%02d" start-time end-time hours mins)))))))

(defun org-clockify--parse-utc-time (time-str)
  "Parse a UTC time string from Clockify into a unix timestamp."
  (when time-str
    (round (float-time (date-to-time time-str)))))

;; The commands `org-clockify-sync', `org-clockify-pull', `org-clockify-push'
;; and `org-clockify-push-all' live in org-clockify-sync.el.

(defun org-clockify-deduplicate-buffer ()
  "Remove duplicate CLOCK entries that share the same Clockify ID.
This cleans up orphaned duplicates created by previous sync bugs."
  (interactive)
  (let ((seen (make-hash-table :test 'equal))
        (count 0))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward org-clock-line-re nil t)
        (let* ((clock-start (line-beginning-position))
               (line-str (buffer-substring-no-properties clock-start (line-end-position)))
               (id (org-clockify--parse-clock-entry-id line-str)))
          (when id
            (if (gethash id seen)
                ;; Found a duplicate! Delete the CLOCK line and its subline.
                (let ((delete-end (save-excursion
                                    (forward-line 1)
                                    (if (looking-at "^[ \t]*clockify:")
                                        (progn (forward-line 1) (point))
                                      (point)))))
                  (delete-region clock-start delete-end)
                  (setq count (1+ count))
                  ;; Move back since we deleted text
                  (goto-char clock-start))
              (puthash id t seen))))))
    (message "Removed %d duplicate Clockify entries." count)))

(defun org-clockify-migrate-inline-ids ()
  "Migrate old-style ;; clockify:ID comments to sub-lines below CLOCK entries.
This is a one-time migration for files that used the previous inline-comment
format.  Run it interactively on any org file to convert all CLOCK lines."
  (interactive)
  (let ((count 0))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "^\\([ \t]*CLOCK:.*\\)  ;; clockify:\\([a-zA-Z0-9]+\\)" nil t)
        (let ((prefix (match-string 1))
              (id    (match-string 2)))
          ;; Replace the whole line: strip the comment, add sub-line
          (replace-match prefix t t)
          (end-of-line)
          (insert (format "\n  clockify:%s" id))
          (setq count (1+ count)))))
    (message "Migrated %d CLOCK line(s) to sub-line format" count)))

(provide 'org-clockify)

;; Load the sync engine from this file's own directory, so that a plain
;; `load-file' of org-clockify.el is enough.
(let ((sync-file (expand-file-name
                  "org-clockify-sync.el"
                  (file-name-directory (or load-file-name buffer-file-name
                                           default-directory)))))
  (when (file-exists-p sync-file)
    (require 'org-clockify-sync sync-file)))

;;; org-clockify.el ends here
