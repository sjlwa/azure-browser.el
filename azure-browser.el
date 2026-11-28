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



(defun azure-get-commands (&optional command)
  "Return parsed Azure CLI help for COMMAND.
COMMAND can be nil, a string, or a list of strings."
  (let ((command
         (cond
          ((null command) nil)
          ((stringp command)
           (split-string command "[ \t]+" t))
          ((and (listp command)
                (cl-every #'stringp command))
           command)
          (t
           (error "Invalid Azure command: %S" command)))))

    (azure--parse-help
     (azure--get-help command))))


;;;; 3. Navigation/model layer
;;;; Responsible for the current path and loaded help data.

(defvar azure--browser-path nil
  "Current Azure CLI command path.")

(defvar azure--browser-data nil
  "Parsed help data for the current Azure CLI path.")

(defun azure-browser--load ()
  "Load help data for the current navigation path."
  (setq azure--browser-data
        (azure-get-commands azure--browser-path)))

(defun azure-browser--context ()
  "Return the current command path as a readable string."
  (if azure--browser-path
      (concat "az " (string-join azure--browser-path " "))
    "az"))

(defun azure-browser--navigate (subgroup)
  "Navigate into SUBGROUP."
  (setq azure--browser-path
        (append azure--browser-path (list subgroup)))
  (azure-browser-refresh))

(defun azure-browser-back ()
  "Navigate one level up."
  (interactive)
  (when azure--browser-path
    (setq azure--browser-path
          (butlast azure--browser-path))
    (azure-browser-refresh)))

(defun azure-browser-reset ()
  "Return to the Azure CLI root."
  (interactive)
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


(defun azure-browser--render (buffer level title items)
  "Render ITEMS in BUFFER as LEVEL entries with TITLE."
  (with-current-buffer (get-buffer-create buffer)
    (unless (derived-mode-p 'azure-browser-mode)
      (azure-browser-mode))

    (setq azure-browser--level level)

    (setq tabulated-list-format
          (vector
           (list title 22 t)
           (list "Description" 70 nil)))

    (setq tabulated-list-entries
          (azure-browser--entries items))

    (tabulated-list-init-header)
    (tabulated-list-print t)))


(defun azure-browser--refresh ()
  "Refresh all three browser buffers."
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
       (azure-browser-show-help entry))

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


;;;; 7. Entry point and window layout

(defun azure-browser ()
  "Open the Azure CLI browser."
  (interactive)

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
