;;; azure-browser.el --- Browse Azure CLI help -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)

;;;; 1. CLI layer
;;;; Responsible only for executing Azure CLI commands.

(defun azure--get-help (command)
  "Return help output for Azure COMMAND.
COMMAND is a list of strings, for example (\"vm\" \"create\")."
  (with-temp-buffer
    (let ((status
           (apply #'call-process
                  "az" nil t nil
                  (append command '("--help")))))
      (unless (and (integerp status) (= status 0))
        (error "Azure CLI help failed for: az %s"
               (string-join command " ")))
      (buffer-string))))


;;;; 2. Parser layer
;;;; Convert Azure CLI help text into structured data.
;;;;
;;;; Result:
;;;; (:groups (...) :subgroups (...) :commands (...))
;;;;
;;;; Each entry is:
;;;; ("name" "description")


(defun azure--parse-help (output)
  "Parse Azure CLI help OUTPUT into a structured plist."
  (let ((section nil)
        (current-entry nil)
        groups
        subgroups
        commands)

    (cl-labels
        ((store-entry ()
           (when current-entry
             (pcase section
               ('groups    (push current-entry groups))
               ('subgroups (push current-entry subgroups))
               ('commands  (push current-entry commands)))
             (setq current-entry nil)))

         (finish-section ()
           (store-entry)
           (setq section nil)))

      (with-temp-buffer
        (insert output)
        (goto-char (point-min))

        (while (not (eobp))
          (let ((line
                 (buffer-substring-no-properties
                  (line-beginning-position)
                  (line-end-position))))

            (cond
             ;; Section headings.
             ((string-match-p "^Group[ \t]*$" line)
              (finish-section)
              (setq section 'groups))

             ((string-match-p "^Subgroups:[ \t]*$" line)
              (finish-section)
              (setq section 'subgroups))

             ((string-match-p "^Commands:[ \t]*$" line)
              (finish-section)
              (setq section 'commands))

             ;; Entry: name, optional colon, optional description.
             ((and section
                   (string-match
                    "^    \\([^ \t:]+\\)[ \t]*\\(?::[ \t]*\\)?\\(.*\\)$"
                    line))
              (store-entry)
              (setq current-entry
                    (list (match-string 1 line)
                          (string-trim (match-string 2 line)))))

             ;; Continuation of a description.
             ((and section
                   current-entry
                   (string-match "^        +\\(.*\\)$" line))
              (setcar
               (cdr current-entry)
               (string-trim
                (concat (cadr current-entry)
                        " "
                        (match-string 1 line)))))

             ;; End of section.
             ((and section
                   (string-match-p "^\\S-" line))
              (finish-section)))

          (forward-line 1)))

      (store-entry))

    (list :groups    (nreverse groups)
          :subgroups (nreverse subgroups)
          :commands  (nreverse commands)))))



(defun azure--normalize-command (command)
  "Normalize COMMAND into a list of strings.
COMMAND can be nil, a string, or a list of strings."
  (cond
   ((null command) nil)
   ((stringp command)
    (split-string command "[ \t]+" t))
   ((and (listp command)
         (cl-every #'stringp command))
    command)
   (t
    (error "Invalid Azure command: %S" command))))


(defun azure-get-commands (&optional command)
  "Return parsed Azure CLI help for COMMAND.
COMMAND can be nil, a string, or a list of strings."
  (azure--parse-help
   (azure--get-help (azure--normalize-command command))))


;;;; 2b. Command details parser
;;;; Parse the help of a single command into command metadata,
;;;; dynamically detected argument sections, and examples.

(defun azure--split-help-sections (output)
  "Split help OUTPUT into an alist of (HEADING . LINES).
A heading is a line with a non-whitespace character in column 0."
  (let (sections
        current-heading
        current-lines)
    (dolist (line (split-string output "\n"))
      (if (string-match-p "^\\S-" line)
          (progn
            (when current-heading
              (push (cons current-heading (nreverse current-lines))
                    sections))
            (setq current-heading line
                  current-lines nil))
        (when current-heading
          (push line current-lines))))
    (when current-heading
      (push (cons current-heading (nreverse current-lines)) sections))
    (nreverse sections)))


(defun azure--join-description (lines)
  "Join LINES into a single description string.
Blank lines and trailing line-continuation backslashes are ignored.
A line break after a trailing hyphen is removed so wrapped
hyphenated words stay joined."
  (let (parts)
    (dolist (line lines)
      (let ((text (string-trim
                   (replace-regexp-in-string "\\\\+$" "" line))))
        (unless (string-empty-p text)
          (if (and parts (string-suffix-p "-" (car parts)))
              (setcar parts (concat (car parts) text))
            (push text parts)))))
    (string-join (nreverse parts) " ")))


(defun azure--extract-tags (text)
  "Return the bracketed tags found in TEXT."
  (let (tags
        (start 0))
    (while (string-match "\\[\\([^]]+\\)\\]" text start)
      (push (match-string 1 text) tags)
      (setq start (match-end 0)))
    (nreverse tags)))


(defun azure--strip-tags (text)
  "Return TEXT with bracketed tags removed and whitespace collapsed."
  (string-trim
   (replace-regexp-in-string
    "[ \t]+" " "
    (replace-regexp-in-string "\\[[^]]+\\]" "" text))))


(defun azure--parse-command-line (lines)
  "Parse the command declaration from LINES.
Return a plist with :name, :full-name and :description, or nil."
  (let ((index 0)
        line)
    (while (and (< index (length lines))
                (string-empty-p (string-trim (nth index lines))))
      (cl-incf index))
    (setq line (nth index lines))
    (when line
      (let* ((trimmed (string-trim line))
             (colon (string-match ":" trimmed))
             (left (if colon
                       (string-trim (substring trimmed 0 colon))
                     trimmed))
             (first (if colon
                        (string-trim (substring trimmed (1+ colon)))
                      ""))
             (continuations (nthcdr (1+ index) lines))
             (tokens (split-string left "[ \t]+" t)))
        (list :name (car (last tokens))
              :full-name left
              :description
              (azure--join-description (cons first continuations)))))))


(defun azure--parse-argument-section (heading lines)
  "Parse one argument section HEADING from LINES."
  (let (entries
        current)
    (cl-labels
        ((flush ()
           (when current
             (push (list :name (nth 0 current)
                         :tags (nth 1 current)
                         :description
                         (azure--join-description
                          (nreverse (nth 2 current))))
                   entries)
             (setq current nil))))
      (dolist (line lines)
        (cond
         ((string-empty-p (string-trim line))
          (flush))
         ((string-match "^    \\(\\S-.*\\)$" line)
          (flush)
          (let* ((text (match-string 1 line))
                 (colon (string-match ":" text))
                 (left (if colon
                           (string-trim (substring text 0 colon))
                         (string-trim text)))
                 (first (if colon
                            (string-trim (substring text (1+ colon)))
                          "")))
            (setq current
                  (list (azure--strip-tags left)
                        (azure--extract-tags left)
                        (list first)))))
         (current
          (push (string-trim line) (nth 2 current)))))
      (flush))
    (list :section heading :entries (nreverse entries))))


(defun azure--parse-examples (lines)
  "Parse EXAMPLES section LINES into a list of (:title :command) plists."
  (let (examples
        title
        command)
    (cl-labels
        ((flush ()
           (when (or title command)
             (push (list :title (string-trim (or title ""))
                         :command
                         (azure--join-description (nreverse command)))
                   examples))
           (setq title nil
                 command nil)))
      (dolist (line lines)
        (cond
         ((string-empty-p (string-trim line))
          (flush))
         ((string-match "^    \\(\\S-.*\\)$" line)
          (if command
              (progn
                (flush)
                (setq title (match-string 1 line)))
            (setq title
                  (if title
                      (azure--join-description
                       (list title (match-string 1 line)))
                    (match-string 1 line)))))
         ((string-match "^     +\\(.*\\)$" line)
          (push (match-string 1 line) command))))
      (flush))
    (nreverse examples)))


(defun azure--parse-command-help (output)
  "Parse Azure CLI command help OUTPUT into a detailed plist.
The result contains :name, :full-name, :description, :arguments
and :examples. Argument categories are detected dynamically from
the section headings."
  (let (name
        full-name
        description
        arguments
        examples)
    (dolist (section (azure--split-help-sections output))
      (let ((heading (car section))
            (lines (cdr section)))
        (cond
         ((string= heading "Command")
          (let ((command (azure--parse-command-line lines)))
            (setq name (plist-get command :name)
                  full-name (plist-get command :full-name)
                  description (plist-get command :description))))
         ((string= heading "Examples")
          (setq examples (azure--parse-examples lines)))
         ((string-match-p "Arguments[ \t]*$" heading)
          (push (azure--parse-argument-section heading lines)
                arguments)))))
    (list :name name
          :full-name full-name
          :description description
          :arguments (nreverse arguments)
          :examples examples)))


(defun azure-get-command-details (command)
  "Return parsed details for Azure command COMMAND.
COMMAND can be nil, a string, or a list of strings."
  (azure--parse-command-help
   (azure--get-help (azure--normalize-command command))))


;;;; 3. Navigation/model layer
;;;; Responsible for the current path and loaded help data.

(defvar azure--browser-path nil
  "Current Azure CLI command path.")

(defvar azure--browser-data nil
  "Parsed help data for the current Azure CLI path.")

(defvar azure--browser-selected-command nil
  "Currently selected command name, or nil in navigation mode.")

(defvar azure--browser-selection-type nil
  "Type of the current selection, or nil in navigation mode.
Currently only `command' is used.")

(defvar azure--browser-command-details nil
  "Parsed details for `azure--browser-selected-command'.")

(defun azure-browser--in-details-p ()
  "Return non-nil when the browser is showing command details."
  (eq azure--browser-selection-type 'command))

(defun azure-browser--clear-selection ()
  "Return the model to navigation mode."
  (setq azure--browser-selected-command nil
        azure--browser-selection-type nil
        azure--browser-command-details nil))

(defun azure-browser--load ()
  "Load help data for the current navigation path."
  (setq azure--browser-data
        (azure-get-commands azure--browser-path)))

(defun azure-browser--load-details ()
  "Load parsed details for the selected command."
  (setq azure--browser-command-details
        (azure-get-command-details
         (append azure--browser-path
                 (list azure--browser-selected-command)))))

(defun azure-browser--select-command (command)
  "Select COMMAND and render its details."
  (setq azure--browser-selected-command command
        azure--browser-selection-type 'command)
  (condition-case err
      (azure-browser--refresh)
    (error
     (azure-browser--clear-selection)
     (signal (car err) (cdr err)))))

(defun azure-browser--context ()
  "Return the current command path as a readable string."
  (if azure--browser-path
      (concat "az " (string-join azure--browser-path " "))
    "az"))

(defun azure-browser--navigate (subgroup)
  "Navigate into SUBGROUP."
  (azure-browser--clear-selection)
  (setq azure--browser-path
        (append azure--browser-path (list subgroup)))
  (azure-browser-refresh))

(defun azure-browser-back ()
  "Navigate one level up, or leave command details."
  (interactive)
  (cond
   ((azure-browser--in-details-p)
    (azure-browser--clear-selection)
    (azure-browser-refresh))
   (azure--browser-path
    (setq azure--browser-path
          (butlast azure--browser-path))
    (azure-browser-refresh))))

(defun azure-browser-reset ()
  "Return to the Azure CLI root."
  (interactive)
  (azure-browser--clear-selection)
  (setq azure--browser-path nil)
  (azure-browser-refresh))


;;;; 4. UI layer
;;;; Three tabulated-list buffers:
;;;;   Groups    -- full width, top
;;;;   Subgroups -- bottom left
;;;;   Commands  -- bottom right

(defconst azure-browser--groups-buffer "*Azure Groups*")
(defconst azure-browser--subgroups-buffer "*Azure Subgroups*")
(defconst azure-browser--commands-buffer "*Azure Commands*")
(defconst azure-browser--help-buffer "*Azure Help*")

(defvar-local azure-browser--level nil
  "Type of entries displayed in this browser buffer.")

(defvar azure-browser-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Do not bind bare ESC: it is Emacs' Meta prefix.
    (define-key map (kbd "M-<up>") #'windmove-up)
    (define-key map (kbd "M-<down>") #'windmove-down)
    (define-key map (kbd "M-<right>") #'windmove-right)
    (define-key map (kbd "M-<left>") #'windmove-left)

    (define-key map (kbd "RET") #'azure-browser-select)
    (define-key map (kbd "g") #'azure-browser-refresh)
    (define-key map (kbd "h") #'azure-browser-raw-help)
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "C-<backspace>") #'azure-browser-back)
    (define-key map (kbd "C-c C-b") #'azure-browser-back)
    (define-key map (kbd "C-c C-r") #'azure-browser-reset)
    map)
  "Keymap for `azure-browser-mode'.")

(define-derived-mode azure-browser-mode tabulated-list-mode "Azure"
  "Major mode for browsing Azure CLI help."
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (setq truncate-lines t))


;;;; 5. UI rendering

(defun azure-browser--entries (items)
  "Convert parsed ITEMS into tabulated-list entries."
  (mapcar
   (lambda (item)
     (list (car item)
           (vector (car item)
                   (cadr item))))
   items))


(defun azure-browser--render-table (buffer level format entries)
  "Render tabulated-list ENTRIES as LEVEL in BUFFER using FORMAT."
  (with-current-buffer (get-buffer-create buffer)
    (unless (derived-mode-p 'azure-browser-mode)
      (azure-browser-mode))

    (setq azure-browser--level level)
    (setq tabulated-list-format format)
    (setq tabulated-list-entries entries)

    (tabulated-list-init-header)
    (tabulated-list-print t)))


(defun azure-browser--render (buffer level title items)
  "Render ITEMS in BUFFER as LEVEL entries with TITLE."
  (azure-browser--render-table
   buffer level
   (vector
    (list title 22 t)
    (list "Description" 70 nil))
   (azure-browser--entries items)))


(defun azure-browser--argument-label (entry)
  "Return the display label for argument ENTRY."
  (let ((name (or (plist-get entry :name) ""))
        (tags (plist-get entry :tags)))
    (if tags
        (concat name " [" (string-join tags ", ") "]")
      name)))


(defun azure-browser--argument-entries (sections)
  "Convert argument SECTIONS into tabulated-list entries.
Emit a heading row for each non-empty section followed by its arguments."
  (let (entries
        (index 0))
    (dolist (section sections)
      (let ((heading (or (plist-get section :section) ""))
            (items (plist-get section :entries)))
        (when items
          (push (list (list 'section index)
                      (vector heading ""))
                entries)
          (cl-incf index)
          (dolist (item items)
            (let ((label (azure-browser--argument-label item)))
              (push (list (list 'argument index)
                          (vector (if (string-prefix-p "--" label)
                                      (concat "   " label)
                                    label)
                                  (or (plist-get item :description) "")))
                    entries))
            (cl-incf index)))))
    (nreverse entries)))


(defun azure-browser--example-entries (examples)
  "Convert EXAMPLES into single-column tabulated-list entries.
Emit each example text followed by its command, indented by three spaces."
  (let (entries
        (index 0))
    (dolist (example examples)
      (let ((title (or (plist-get example :title) ""))
            (command (or (plist-get example :command) "")))
        (unless (string-empty-p title)
          (push (list (list 'example index)
                      (vector title))
                entries))
        (push (list (list 'command index)
                    (vector (concat "   " command)))
              entries)
        (cl-incf index)))
    (nreverse entries)))


(defun azure-browser--render-command-details ()
  "Render the selected command details in the three browser buffers."
  (let* ((details azure--browser-command-details)
         (full-name (or (plist-get details :full-name)
                        (azure-browser--context)))
         (description (or (plist-get details :description) ""))
         (sections (plist-get details :arguments))
         (examples (plist-get details :examples)))

    ;; Top: selected command.
    (azure-browser--render-table
     azure-browser--groups-buffer
     'command
     (vector
      (list "Command" 30 t)
      (list "Description" 70 nil))
     (list (list full-name
                 (vector full-name description))))

    ;; Bottom left: argument categories and entries.
    (azure-browser--render-table
     azure-browser--subgroups-buffer
     'arguments
     (vector
      (list "Argument" 30 nil)
      (list "Description" 70 nil))
     (azure-browser--argument-entries sections))

    ;; Bottom right: examples.
    (azure-browser--render-table
     azure-browser--commands-buffer
     'examples
     (vector
      (list "Example" 70 nil))
     (azure-browser--example-entries examples))))


(defun azure-browser--refresh-navigation ()
  "Load and render the current navigation context."
  (azure-browser--load)

  (let* ((groups (plist-get azure--browser-data :groups))
         (subgroups (plist-get azure--browser-data :subgroups))
         (commands (plist-get azure--browser-data :commands)))

    ;; Top buffer: current group/context.
    (azure-browser--render
     azure-browser--groups-buffer
     'groups
     "Group"
     (or groups
         (list (list (azure-browser--context) ""))))

    ;; Bottom left: available subgroups.
    (azure-browser--render
     azure-browser--subgroups-buffer
     'subgroups
     "Subgroup"
     subgroups)

    ;; Bottom right: available commands.
    (azure-browser--render
     azure-browser--commands-buffer
     'commands
     "Command"
     commands)))


(defun azure-browser--refresh-details ()
  "Load and render details for the selected command."
  (azure-browser--load-details)
  (azure-browser--render-command-details))


(defun azure-browser--refresh ()
  "Refresh the browser according to the current mode."
  (if (azure-browser--in-details-p)
      (azure-browser--refresh-details)
    (azure-browser--refresh-navigation)))


(defun azure-browser-refresh ()
  "Refresh the browser."
  (interactive)
  (condition-case err
      (progn
        (azure-browser--refresh)
        (message "Azure context: %s"
                 (azure-browser--context)))
    (error
     (message "Azure browser error: %s"
              (error-message-string err)))))


;;;; 6. Selection/actions

(defun azure-browser-select ()
  "Perform the action associated with the selected entry."
  (interactive)
  (let ((entry (tabulated-list-get-id)))
    (unless entry
      (user-error "No entry selected"))

    (pcase azure-browser--level
      ('subgroups
       (azure-browser--navigate entry))

      ('commands
       (azure-browser--select-command entry))

      ('groups
       (message "Current context: %s"
                (azure-browser--context)))

      (_
       (user-error "Unknown browser buffer")))))


(defun azure-browser-show-help (command)
  "Display help for COMMAND in the current Azure context."
  (let ((args (append azure--browser-path
                     (list command))))
    (with-current-buffer
        (get-buffer-create azure-browser--help-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (let ((status
               (apply #'call-process
                      "az" nil t nil
                      (append args '("--help")))))
          (unless (and (integerp status) (= status 0))
            (error "Could not retrieve help for: az %s"
                   (string-join args " "))))
        (goto-char (point-min))
        (view-mode 1))
      (pop-to-buffer azure-browser--help-buffer))))


(defun azure-browser-raw-help ()
  "Display raw help for the selected command."
  (interactive)
  (let ((command
         (or azure--browser-selected-command
             (and (eq azure-browser--level 'commands)
                  (tabulated-list-get-id)))))
    (unless command
      (user-error "No command selected"))
    (azure-browser-show-help command)))


;;;; 7. Entry point and window layout

(defun azure-browser ()
  "Open the Azure CLI browser."
  (interactive)

  (azure-browser--clear-selection)
  (setq azure--browser-path nil)

  (condition-case err
      (azure-browser--refresh)
    (error
     (user-error "Could not start Azure browser: %s"
                 (error-message-string err))))

  (let ((groups (get-buffer-create azure-browser--groups-buffer))
        (subgroups (get-buffer-create azure-browser--subgroups-buffer))
        (commands (get-buffer-create azure-browser--commands-buffer)))

    (delete-other-windows)

    ;; Top: groups/context.
    (set-window-buffer (selected-window) groups)
    (let ((bottom (split-window-below 6)))
      ;; Bottom left: subgroups.
      (set-window-buffer bottom subgroups)

      ;; Bottom right: commands.
      (let ((right (split-window-right nil bottom)))
        (set-window-buffer right commands)))

    ;; Start with the subgroup list selected.
    (select-window
     (get-buffer-window subgroups))))


(provide 'azure-browser)
;;; azure-browser.el ends here
