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

(defvar azure--browser-builder-arguments nil
  "Argument entries included in the command builder.")

(defvar azure--browser-builder-values nil
  "Alist mapping argument primary names to entered values.")

(defun azure-browser--in-details-p ()
  "Return non-nil when the browser is showing command details."
  (eq azure--browser-selection-type 'command))

(defun azure-browser--clear-selection ()
  "Return the model to navigation mode."
  (setq azure--browser-selected-command nil
        azure--browser-selection-type nil
        azure--browser-command-details nil
        azure--browser-builder-arguments nil
        azure--browser-builder-values nil))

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

(defun azure-browser--argument-primary-name (entry)
  "Return the primary flag name for argument ENTRY."
  (car (split-string (or (plist-get entry :name) "")
                     "[ \t]+" t)))

(defun azure-browser--argument-required-p (entry)
  "Return non-nil when argument ENTRY is required."
  (member "Required" (plist-get entry :tags)))

(defun azure-browser--all-arguments ()
  "Return all argument entries from the current command details."
  (cl-loop for section in (plist-get azure--browser-command-details :arguments)
           append (plist-get section :entries)))

(defun azure-browser--find-argument (primary)
  "Return the argument entry whose primary name is PRIMARY."
  (cl-find primary (azure-browser--all-arguments)
           :key #'azure-browser--argument-primary-name
           :test #'equal))

(defun azure-browser--builder-contains-p (primary)
  "Return non-nil when PRIMARY is included in the builder."
  (cl-some (lambda (entry)
             (equal primary (azure-browser--argument-primary-name entry)))
           azure--browser-builder-arguments))

(defun azure-browser--builder-add-argument (entry)
  "Add argument ENTRY to the builder unless it is already present."
  (let ((primary (azure-browser--argument-primary-name entry)))
    (unless (azure-browser--builder-contains-p primary)
      (setq azure--browser-builder-arguments
            (append azure--browser-builder-arguments (list entry))))))

(defun azure-browser--builder-remove-argument (primary)
  "Remove the argument named PRIMARY from the builder."
  (setq azure--browser-builder-arguments
        (cl-remove primary azure--browser-builder-arguments
                   :key #'azure-browser--argument-primary-name
                   :test #'equal))
  (setq azure--browser-builder-values
        (cl-remove primary azure--browser-builder-values
                   :key #'car
                   :test #'equal)))

(defun azure-browser--builder-value (primary)
  "Return the value entered for argument PRIMARY, or an empty string."
  (or (cdr (assoc primary azure--browser-builder-values)) ""))

(defun azure-browser--builder-set-value (primary value)
  "Set the value for argument PRIMARY to VALUE."
  (setq azure--browser-builder-values
        (cl-remove primary azure--browser-builder-values
                   :key #'car
                   :test #'equal))
  (unless (string-empty-p value)
    (push (cons primary value) azure--browser-builder-values)))

(defun azure-browser--builder-init ()
  "Start the builder with the required arguments."
  (setq azure--browser-builder-arguments
        (cl-remove-if-not #'azure-browser--argument-required-p
                          (azure-browser--all-arguments))
        azure--browser-builder-values nil))

(defun azure-browser--builder-reconcile ()
  "Synchronize builder state with the current command details."
  (let ((previous azure--browser-builder-arguments)
        required
        selected)
    (dolist (entry (azure-browser--all-arguments))
      (when (azure-browser--argument-required-p entry)
        (push entry required)))

    (dolist (entry previous)
      (let* ((primary (azure-browser--argument-primary-name entry))
             (current (azure-browser--find-argument primary)))
        (when (and current
                   (not (azure-browser--argument-required-p current)))
          (push current selected))))

    (setq azure--browser-builder-arguments
          (append (nreverse required) (nreverse selected)))

    (let ((valid (mapcar #'azure-browser--argument-primary-name
                         azure--browser-builder-arguments)))
      (setq azure--browser-builder-values
            (cl-remove-if-not (lambda (pair) (member (car pair) valid))
                              azure--browser-builder-values)))))

(defun azure-browser--select-command (command)
  "Select COMMAND and start its command builder."
  (setq azure--browser-selected-command command
        azure--browser-selection-type 'command
        azure--browser-builder-arguments nil
        azure--browser-builder-values nil)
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
(defconst azure-browser--output-buffer "*Azure Output*")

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
    (define-key map (kbd "c") #'azure-browser-copy-command)
    (define-key map (kbd "d") #'azure-browser-remove-argument)
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "C-<backspace>") #'azure-browser-back)
    (define-key map (kbd "C-c C-b") #'azure-browser-back)
    (define-key map (kbd "C-c C-r") #'azure-browser-reset)
    (define-key map (kbd "C-c C-c") #'azure-browser-execute-command)
    map)
  "Keymap for `azure-browser-mode'.")

(define-derived-mode azure-browser-mode tabulated-list-mode "Azure"
  "Major mode for browsing Azure CLI help."
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (setq truncate-lines t))


;;;; 5. UI rendering

(defun azure-browser--entries (items &optional face)
  "Convert parsed ITEMS into tabulated-list entries.
When FACE is non-nil, apply it to the first column."
  (mapcar
   (lambda (item)
     (let ((label (car item)))
       (list (car item)
             (vector (if face
                         (propertize label 'face face)
                       label)
                     (cadr item)))))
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
   (azure-browser--entries
    items
    (and (memq level '(subgroups commands))
         'font-lock-keyword-face))))


(defun azure-browser--argument-label (entry)
  "Return the display label for argument ENTRY."
  (let ((name (or (plist-get entry :name) ""))
        (tags (plist-get entry :tags)))
    (if tags
        (concat name " [" (string-join tags ", ") "]")
      name)))


(defun azure-browser--argument-entries (sections)
  "Convert argument SECTIONS into tabulated-list entries.
Emit a heading row for each non-empty section followed by its arguments,
with a blank row between sections."
  (let (entries
        (index 0)
        (first t))
    (dolist (section sections)
      (let ((heading (or (plist-get section :section) ""))
            (items (plist-get section :entries)))
        (when items
          (unless first
            (push (list (list 'argument-spacer index)
                        (vector "" ""))
                  entries))
          (setq first nil)
          (push (list (list 'section index)
                      (vector heading ""))
                entries)
          (cl-incf index)
          (dolist (item items)
            (let* ((primary (azure-browser--argument-primary-name item))
                   (label (azure-browser--argument-label item))
                   (display (if (string-prefix-p "--" label)
                                (concat "   " label)
                              label))
                   (description (or (plist-get item :description) "")))
              (when (or (azure-browser--argument-required-p item)
                        (azure-browser--builder-contains-p primary))
                (setq display
                      (propertize display 'face 'font-lock-keyword-face)))
              (push (list (list 'argument index primary)
                          (vector display description))
                    entries))
            (cl-incf index)))))
    (nreverse entries)))


(defun azure-browser--example-entries (examples)
  "Convert EXAMPLES into single-column tabulated-list entries.
Emit each example text followed by its command, indented by three spaces,
with a blank row between examples."
  (let (entries
        (index 0)
        (first t))
    (dolist (example examples)
      (unless first
        (push (list (list 'example-spacer index)
                    (vector ""))
              entries))
      (setq first nil)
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


(defun azure-browser--builder-entries ()
  "Return tabulated-list entries for the command builder."
  (let (entries)
    (push (list '(builder-command)
                (vector (or (plist-get azure--browser-command-details :full-name)
                            (azure-browser--context))
                        ""))
          entries)
    (push (list '(builder-spacer)
                (vector "" ""))
          entries)

    (dolist (entry azure--browser-builder-arguments)
      (let* ((primary (azure-browser--argument-primary-name entry))
             (label (azure-browser--argument-label entry)))
        (push (list (list 'builder-argument primary)
                    (vector (if (string-prefix-p "--" label)
                                (concat "   " label)
                              label)
                            (azure-browser--builder-value primary)))
              entries)))

    (nreverse entries)))


(defun azure-browser--render-builder ()
  "Render the command builder in the top buffer."
  (azure-browser--render-table
   azure-browser--groups-buffer
   'builder
   (vector
    (list "Argument" 35 nil)
    (list "Value" 65 nil))
   (azure-browser--builder-entries)))


(defun azure-browser--render-arguments-reference ()
  "Render the argument reference for the selected command."
  (azure-browser--render-table
   azure-browser--subgroups-buffer
   'arguments
   (vector
    (list "Argument" 30 nil)
    (list "Description" 70 nil))
   (azure-browser--argument-entries
    (plist-get azure--browser-command-details :arguments))))


(defun azure-browser--render-command-details ()
  "Render the command builder and reference details."
  (let* ((details azure--browser-command-details)
         (examples (plist-get details :examples)))

    ;; Top: command builder.
    (azure-browser--render-builder)

    ;; Bottom left: argument categories and entries.
    (azure-browser--render-arguments-reference)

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
  (azure-browser--builder-reconcile)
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

(defun azure-browser--builder-read-value (primary)
  "Read a value for argument PRIMARY without changing builder state."
  (let* ((entry (azure-browser--find-argument primary))
         (label (if entry
                    (azure-browser--argument-label entry)
                  primary)))
    (read-string (format "Value for %s: " label)
                 (azure-browser--builder-value primary))))

(defun azure-browser--builder-edit-value (primary)
  "Prompt for and store the value of argument PRIMARY."
  (let ((value (azure-browser--builder-read-value primary)))
    (azure-browser--builder-set-value primary value)
    (azure-browser--render-builder)
    value))

(defun azure-browser--builder-select-reference (primary)
  "Toggle or edit the argument named PRIMARY from the reference list."
  (let ((entry (azure-browser--find-argument primary)))
    (unless entry
      (user-error "Argument not found: %s" primary))
    (cond
     ((not (azure-browser--builder-contains-p primary))
      (let ((value (azure-browser--builder-read-value primary)))
        (azure-browser--builder-add-argument entry)
        (azure-browser--builder-set-value primary value)
        (azure-browser--render-builder)
        (azure-browser--render-arguments-reference)))

     ((azure-browser--argument-required-p entry)
      (azure-browser--builder-edit-value primary))

     (t
      (azure-browser--builder-remove-argument primary)
      (azure-browser--render-builder)
      (azure-browser--render-arguments-reference)
      (message "Removed %s" primary)))))

(defun azure-browser--builder-command-string ()
  "Return the command string built from the current builder state."
  (let ((parts (list (or (plist-get azure--browser-command-details :full-name)
                         (azure-browser--context)))))
    (dolist (entry azure--browser-builder-arguments)
      (let* ((primary (azure-browser--argument-primary-name entry))
             (value (azure-browser--builder-value primary)))
        (setq parts (append parts (list primary)))
        (unless (string-empty-p value)
          (setq parts (append parts
                              (list (shell-quote-argument value)))))))
    (string-join parts " ")))

(defun azure-browser-copy-command ()
  "Copy the command under construction and show it."
  (interactive)
  (unless (eq azure-browser--level 'builder)
    (user-error "Not in the command builder"))
  (let ((command (azure-browser--builder-command-string)))
    (kill-new command)
    (message "%s" command)
    command))

(defun azure-browser-remove-argument ()
  "Remove the selected optional argument from the builder."
  (interactive)
  (unless (eq azure-browser--level 'builder)
    (user-error "Not in the command builder"))
  (let* ((id (tabulated-list-get-id))
         (primary (and (listp id)
                       (eq (car id) 'builder-argument)
                       (cadr id)))
         (entry (and primary (azure-browser--find-argument primary))))
    (unless entry
      (user-error "No argument selected"))
    (when (azure-browser--argument-required-p entry)
      (user-error "Required argument cannot be removed: %s" primary))
    (azure-browser--builder-remove-argument primary)
    (azure-browser--render-builder)
    (azure-browser--render-arguments-reference)
    (message "Removed %s" primary)))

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

      ('builder
       (let ((id (tabulated-list-get-id)))
         (pcase (car-safe id)
           ('builder-argument
            (azure-browser--builder-edit-value (cadr id)))
           ('builder-command
            (message "Current command: %s"
                     (or (plist-get azure--browser-command-details :full-name)
                         (azure-browser--context))))
           (_
            (message "No action for this row")))))

      ('arguments
       (let ((id (tabulated-list-get-id)))
         (cond
          ((eq (car-safe id) 'argument)
           (azure-browser--builder-select-reference (nth 2 id)))
          ((eq (car-safe id) 'section)
           (message "No action for section heading"))
          (t
           (message "No action for this row")))))

      ('examples
       (message "No action for examples"))

      (_
       (user-error "Unknown browser buffer")))))


(defun azure-browser-execute-command ()
  "Execute the current command.
In the builder, use the command under construction.  In navigation,
use the current Azure context.  Show combined stdout and stderr in
`azure-browser--output-buffer'."
  (interactive)
  (let* ((command (azure-browser--builder-command-string))
         (buffer (get-buffer-create azure-browser--output-buffer))
         (status nil))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Command: %s\n\n" command))
        (setq status
              (condition-case err
                  (call-process "sh" nil t nil "-c"
                                (concat command " 2>&1"))
                (error
                 (insert (format "Error: %s\n" (error-message-string err)))
                 nil)))
        (insert (format "\n\nExit status: %s\n" (or status "error")))
        (goto-char (point-min)))
      (setq buffer-read-only t))
    (pop-to-buffer buffer)
    (message "Executed: %s (status %s)" command (or status "error"))
    status))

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
