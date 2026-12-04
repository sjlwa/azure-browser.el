;;; azure-browser-test.el --- Tests for azure-browser -*- lexical-binding: t; -*-

(require 'ert)
(require 'azure-browser)

;;;; Helpers

(defconst azure-test--sample-help
  "Group
    azure-cli : Command-line tools for Azure.

Subgroups:
    account : Manage Azure subscription information.
    vm : Manage Linux or Windows virtual machines.

Commands:
    login : Log in to Azure.
    logout : Log out to remove access to Azure subscriptions.
")

(defconst azure-test--command-help
  "
Command
    az vm create : Create an Azure Virtual Machine.
        For an end-to-end tutorial, see https://learn.microsoft.com/azure/virtual-
        machines/linux/quick-create-cli.

Arguments
    --name -n                                          [Required] : Name of the virtual
                                                                    machine.
    --accept-term                                                 : Accept the license
                                                                    agreement and privacy
                                                                    statement.
    --count                                             [Preview] : Number of virtual
                                                                    machines to create.

Authentication Arguments
    --admin-password                                              : Password for the VM
                                                                    if authentication
                                                                    type is 'Password'.

Global Arguments
    --output -o                                                   : Output format.
                                                                    Allowed values: json.

Examples
    Create a default Ubuntu2204 VM with automatic SSH authentication.
        az vm create -n MyVm -g MyResourceGroup --image Ubuntu2204


    Create a default RedHat VM with automatic SSH authentication using an image URN.
        az vm create -n MyVm -g MyResourceGroup --image RedHat:RHEL:7-RAW:7.4.2018010506
")

(defconst azure-test--examples-multiline
  "
Examples
    Create a storage account 'mystorageaccount' in resource group 'MyResourceGroup' in the West US
    region with locally redundant storage.
        az storage account create -n mystorageaccount -g MyResourceGroup -l westus --sku
        Standard_LRS
")

(defmacro azure-test--with-killed-buffers (buffers &rest body)
  "Run BODY then kill each buffer name in BUFFERS."
  (declare (indent 1))
  `(unwind-protect
       (progn ,@body)
     (dolist (buf ,buffers)
       (when (get-buffer buf)
         (kill-buffer buf)))))


;;;; Parser layer

(ert-deftest azure-browser-test-parse-help-full ()
  "Parse a realistic help output into all three sections."
  (let ((parsed (azure--parse-help azure-test--sample-help)))
    (should (equal (plist-get parsed :groups)
                   '(("azure-cli" "Command-line tools for Azure."))))
    (should (equal (plist-get parsed :subgroups)
                   '(("account" "Manage Azure subscription information.")
                     ("vm" "Manage Linux or Windows virtual machines."))))
    (should (equal (plist-get parsed :commands)
                   '(("login" "Log in to Azure.")
                     ("logout" "Log out to remove access to Azure subscriptions."))))))

(ert-deftest azure-browser-test-parse-help-description-with-colon ()
  "Keep colons that appear inside a description."
  (let ((parsed (azure--parse-help
                 "Commands:\n    foo : format key:value pairs.\n")))
    (should (equal (plist-get parsed :commands)
                   '(("foo" "format key:value pairs."))))))

(ert-deftest azure-browser-test-parse-help-no-description ()
  "An entry without a description gets an empty string."
  (let ((parsed (azure--parse-help "Commands:\n    foo\n")))
    (should (equal (plist-get parsed :commands) '(("foo" ""))))))

(ert-deftest azure-browser-test-parse-help-optional-colon ()
  "An entry may omit the separating colon."
  (let ((parsed (azure--parse-help "Commands:\n    foo   does a thing\n")))
    (should (equal (plist-get parsed :commands)
                   '(("foo" "does a thing"))))))

(ert-deftest azure-browser-test-parse-help-continuation ()
  "Continuation lines are joined onto the previous description."
  (let ((parsed (azure--parse-help
                 (concat "Commands:\n"
                         "    foo : This is a long\n"
                         "          description that continues.\n"))))
    (should (equal (plist-get parsed :commands)
                   '(("foo" "This is a long description that continues."))))))

(ert-deftest azure-browser-test-parse-help-empty ()
  "Empty or irrelevant output produces empty sections."
  (let ((parsed (azure--parse-help "nothing useful here\n")))
    (should-not (plist-get parsed :groups))
    (should-not (plist-get parsed :subgroups))
    (should-not (plist-get parsed :commands))))

(ert-deftest azure-browser-test-parse-help-section-boundaries ()
  "A new heading finalizes the previous section."
  (let ((parsed (azure--parse-help
                 (concat "Subgroups:\n"
                         "    vm : Virtual machines.\n"
                         "\n"
                         "Commands:\n"
                         "    create : Create a VM.\n"))))
    (should (equal (plist-get parsed :subgroups)
                   '(("vm" "Virtual machines."))))
    (should (equal (plist-get parsed :commands)
                   '(("create" "Create a VM."))))))

(ert-deftest azure-browser-test-parse-help-ends-on-unindented-text ()
  "Non-indented text terminates the current section."
  (let ((parsed (azure--parse-help
                 (concat "Commands:\n"
                         "    login : Log in.\n"
                         "Some footer text\n"
                         "    ignored : Not part of a section.\n"))))
    (should (equal (plist-get parsed :commands) '(("login" "Log in."))))))

(ert-deftest azure-browser-test-parse-help-ignores-entries-without-section ()
  "Indented entries before any heading are ignored."
  (let ((parsed (azure--parse-help "    orphan : Nobody owns me.\n")))
    (should-not (plist-get parsed :groups))
    (should-not (plist-get parsed :subgroups))
    (should-not (plist-get parsed :commands))))


;;;; Command details parser (phase 2)

(ert-deftest azure-browser-test-parse-command-help-command ()
  "Parse the command name, full name and multiline description."
  (let ((parsed (azure--parse-command-help azure-test--command-help)))
    (should (equal (plist-get parsed :name) "create"))
    (should (equal (plist-get parsed :full-name) "az vm create"))
    (should (equal (plist-get parsed :description)
                   (concat "Create an Azure Virtual Machine. "
                           "For an end-to-end tutorial, see "
                           "https://learn.microsoft.com/azure/virtual-"
                           "machines/linux/quick-create-cli.")))))

(ert-deftest azure-browser-test-parse-command-help-argument-sections ()
  "Detect argument categories dynamically, preserving their order."
  (let ((parsed (azure--parse-command-help azure-test--command-help)))
    (should (equal (mapcar (lambda (section)
                             (plist-get section :section))
                           (plist-get parsed :arguments))
                   '("Arguments"
                     "Authentication Arguments"
                     "Global Arguments")))))

(ert-deftest azure-browser-test-parse-command-help-argument-entries ()
  "Parse argument names, tags and multiline descriptions."
  (let* ((parsed (azure--parse-command-help azure-test--command-help))
         (entries (plist-get (car (plist-get parsed :arguments)) :entries)))
    (should (equal (nth 0 entries)
                   '(:name "--name -n"
                     :tags ("Required")
                     :description "Name of the virtual machine.")))
    (should (equal (nth 1 entries)
                   '(:name "--accept-term"
                     :tags nil
                     :description
                     "Accept the license agreement and privacy statement.")))
    (should (equal (nth 2 entries)
                   '(:name "--count"
                     :tags ("Preview")
                     :description "Number of virtual machines to create.")))))

(ert-deftest azure-browser-test-parse-command-help-examples ()
  "Parse multiple examples with titles and commands."
  (let ((examples (plist-get (azure--parse-command-help azure-test--command-help)
                             :examples)))
    (should (equal examples
                   '((:title "Create a default Ubuntu2204 VM with automatic SSH authentication."
                      :command "az vm create -n MyVm -g MyResourceGroup --image Ubuntu2204")
                     (:title "Create a default RedHat VM with automatic SSH authentication using an image URN."
                      :command "az vm create -n MyVm -g MyResourceGroup --image RedHat:RHEL:7-RAW:7.4.2018010506"))))))

(ert-deftest azure-browser-test-parse-command-help-multiline-example ()
  "Join wrapped example titles and commands."
  (let ((examples (plist-get (azure--parse-command-help
                              azure-test--examples-multiline)
                             :examples)))
    (should (equal examples
                   '((:title
                      "Create a storage account 'mystorageaccount' in resource group 'MyResourceGroup' in the West US region with locally redundant storage."
                      :command
                      "az storage account create -n mystorageaccount -g MyResourceGroup -l westus --sku Standard_LRS"))))))

(ert-deftest azure-browser-test-parse-command-help-missing-sections ()
  "Missing argument categories and examples yield nil."
  (let ((parsed (azure--parse-command-help
                 "\nCommand\n    az vm show : Get the details of a VM.\n")))
    (should (equal (plist-get parsed :name) "show"))
    (should (equal (plist-get parsed :description) "Get the details of a VM."))
    (should-not (plist-get parsed :arguments))
    (should-not (plist-get parsed :examples))))

(ert-deftest azure-browser-test-parse-command-help-ignores-unknown-headings ()
  "Ignore non-argument headings such as extension warnings."
  (let ((parsed (azure--parse-command-help
                 (concat "WARNING: The behavior of this command has been altered.\n"
                         "Command\n"
                         "    az storage account create : Create a storage account.\n"
                         "\n"
                         "Arguments\n"
                         "    --name : The account name.\n"))))
    (should (equal (plist-get parsed :name) "create"))
    (should (equal (mapcar (lambda (section)
                             (plist-get section :section))
                           (plist-get parsed :arguments))
                   '("Arguments")))))

(ert-deftest azure-browser-test-parse-command-help-example-backslash ()
  "Remove line-continuation backslashes from example commands."
  (let ((parsed (azure--parse-command-help
                 (concat "Examples\n"
                         "    A command.\n"
                         "        az vm create --subnet subnet1 \\\n"
                         "        --availability-set Foo\n"))))
    (should (equal (plist-get parsed :examples)
                   '((:title "A command."
                      :command
                      "az vm create --subnet subnet1 --availability-set Foo"))))))

(ert-deftest azure-browser-test-get-command-details ()
  "Fetch and parse command help through the CLI layer."
  (let (captured)
    (cl-letf (((symbol-function 'azure--get-help)
               (lambda (command)
                 (setq captured command)
                 azure-test--command-help)))
      (let ((parsed (azure-get-command-details "vm   create")))
        (should (equal captured '("vm" "create")))
        (should (equal (plist-get parsed :full-name) "az vm create"))))))

(ert-deftest azure-browser-test-normalize-command ()
  "Normalize nil, string and list command forms."
  (should-not (azure--normalize-command nil))
  (should (equal (azure--normalize-command "vm  create") '("vm" "create")))
  (should (equal (azure--normalize-command '("vm" "create")) '("vm" "create")))
  (should-error (azure--normalize-command 42) :type 'error)
  (should-error (azure--normalize-command '("vm" 1)) :type 'error))


;;;; CLI layer

(ert-deftest azure-browser-test-get-help-returns-output ()
  "Return the output of a successful `az ... --help' call."
  (let (captured)
    (cl-letf (((symbol-function 'call-process)
               (lambda (_program _infile _destination _display &rest args)
                 (setq captured args)
                 (insert "help text")
                 0)))
      (should (equal (azure--get-help '("vm" "create")) "help text"))
      (should (equal captured '("vm" "create" "--help"))))))

(ert-deftest azure-browser-test-get-help-signals-on-failure ()
  "Signal an error when the CLI command fails."
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _) 1)))
    (should-error (azure--get-help '("vm")) :type 'error)))

(ert-deftest azure-browser-test-get-commands-parses ()
  "Parse the output returned by the CLI layer."
  (cl-letf (((symbol-function 'azure--get-help)
             (lambda (_command) azure-test--sample-help)))
    (let ((parsed (azure-get-commands '("vm"))))
      (should (equal (plist-get parsed :commands)
                     '(("login" "Log in to Azure.")
                       ("logout" "Log out to remove access to Azure subscriptions.")))))))

(ert-deftest azure-browser-test-get-commands-nil ()
  "A nil command is passed through as an empty list."
  (let (captured)
    (cl-letf (((symbol-function 'azure--get-help)
               (lambda (command) (setq captured command) "")))
      (azure-get-commands nil)
      (should (equal captured nil)))))

(ert-deftest azure-browser-test-get-commands-string ()
  "A string command is split on whitespace."
  (let (captured)
    (cl-letf (((symbol-function 'azure--get-help)
               (lambda (command) (setq captured command) "")))
      (azure-get-commands "vm   create")
      (should (equal captured '("vm" "create"))))))

(ert-deftest azure-browser-test-get-commands-list ()
  "A list command is passed through unchanged."
  (let (captured)
    (cl-letf (((symbol-function 'azure--get-help)
               (lambda (command) (setq captured command) "")))
      (azure-get-commands '("vm" "create"))
      (should (equal captured '("vm" "create"))))))

(ert-deftest azure-browser-test-get-commands-invalid ()
  "Invalid command types signal an error before running the CLI."
  (cl-letf (((symbol-function 'azure--get-help)
             (lambda (_command) (error "should not be called"))))
    (should-error (azure-get-commands 42) :type 'error)
    (should-error (azure-get-commands '("vm" 1)) :type 'error)))


;;;; Navigation/model layer

(ert-deftest azure-browser-test-context ()
  "Render the current path as a readable command."
  (let ((azure--browser-path nil))
    (should (equal (azure-browser--context) "az")))
  (let ((azure--browser-path '("vm" "create")))
    (should (equal (azure-browser--context) "az vm create"))))

(ert-deftest azure-browser-test-load-stores-data ()
  "Loading stores parsed data for the current path."
  (let ((azure--browser-path '("vm"))
        (azure--browser-data nil))
    (cl-letf (((symbol-function 'azure-get-commands)
               (lambda (command)
                 (should (equal command '("vm")))
                 '(:groups nil :subgroups nil :commands (("create" "Create."))))))
      (azure-browser--load)
      (should (equal azure--browser-data
                     '(:groups nil :subgroups nil :commands (("create" "Create."))))))))

(ert-deftest azure-browser-test-navigate ()
  "Navigating appends the subgroup and refreshes."
  (let ((azure--browser-path '("vm"))
        refreshed)
    (cl-letf (((symbol-function 'azure-browser-refresh)
               (lambda () (setq refreshed t))))
      (azure-browser--navigate "create")
      (should (equal azure--browser-path '("vm" "create")))
      (should refreshed))))

(ert-deftest azure-browser-test-back ()
  "Going back removes the last path element and refreshes."
  (let ((azure--browser-path '("vm" "create"))
        (refreshes 0))
    (cl-letf (((symbol-function 'azure-browser-refresh)
               (lambda () (cl-incf refreshes))))
      (azure-browser-back)
      (should (equal azure--browser-path '("vm")))
      (should (= refreshes 1)))))

(ert-deftest azure-browser-test-back-at-root ()
  "Going back at the root does nothing."
  (let ((azure--browser-path nil)
        (refreshes 0))
    (cl-letf (((symbol-function 'azure-browser-refresh)
               (lambda () (cl-incf refreshes))))
      (azure-browser-back)
      (should-not azure--browser-path)
      (should (= refreshes 0)))))

(ert-deftest azure-browser-test-reset ()
  "Resetting clears the path and refreshes."
  (let ((azure--browser-path '("vm" "create"))
        (refreshes 0))
    (cl-letf (((symbol-function 'azure-browser-refresh)
               (lambda () (cl-incf refreshes))))
      (azure-browser-reset)
      (should-not azure--browser-path)
      (should (= refreshes 1)))))


;;;; Selection model (phase 3)

(ert-deftest azure-browser-test-in-details-p ()
  "Only the command selection type means details mode."
  (let ((azure--browser-selection-type nil))
    (should-not (azure-browser--in-details-p)))
  (let ((azure--browser-selection-type 'command))
    (should (azure-browser--in-details-p))))

(ert-deftest azure-browser-test-clear-selection ()
  "Clearing a selection resets all selection state."
  (let ((azure--browser-selected-command "create")
        (azure--browser-selection-type 'command)
        (azure--browser-command-details '(:name "create")))
    (azure-browser--clear-selection)
    (should-not azure--browser-selected-command)
    (should-not azure--browser-selection-type)
    (should-not azure--browser-command-details)))

(ert-deftest azure-browser-test-load-details ()
  "Load details for the path plus the selected command."
  (let ((azure--browser-path '("vm"))
        (azure--browser-selected-command "create")
        (azure--browser-command-details nil))
    (cl-letf (((symbol-function 'azure-get-command-details)
               (lambda (command)
                 (should (equal command '("vm" "create")))
                 '(:name "create"))))
      (azure-browser--load-details)
      (should (equal azure--browser-command-details '(:name "create"))))))

(ert-deftest azure-browser-test-select-command ()
  "Selecting a command sets the model and refreshes without moving the path."
  (let ((azure--browser-path '("vm"))
        (azure--browser-selected-command nil)
        (azure--browser-selection-type nil)
        (azure--browser-command-details nil)
        (azure--browser-builder-arguments '((:name "--old")))
        (azure--browser-builder-values '(("--old" . "x")))
        (refreshes 0))
    (cl-letf (((symbol-function 'azure-browser--refresh)
               (lambda () (cl-incf refreshes))))
      (azure-browser--select-command "create")
      (should (equal azure--browser-path '("vm")))
      (should (equal azure--browser-selected-command "create"))
      (should (eq azure--browser-selection-type 'command))
      (should-not azure--browser-builder-arguments)
      (should-not azure--browser-builder-values)
      (should (= refreshes 1)))))

(ert-deftest azure-browser-test-select-command-error-clears-selection ()
  "A failed refresh clears the partial selection."
  (let ((azure--browser-selected-command nil)
        (azure--browser-selection-type nil)
        (azure--browser-command-details nil))
    (cl-letf (((symbol-function 'azure-browser--refresh)
               (lambda () (error "boom"))))
      (should-error (azure-browser--select-command "create") :type 'error)
      (should-not azure--browser-selected-command)
      (should-not azure--browser-selection-type)
      (should-not azure--browser-command-details))))

(ert-deftest azure-browser-test-navigate-clears-selection ()
  "Navigating into a subgroup leaves details mode."
  (let ((azure--browser-path '("vm"))
        (azure--browser-selected-command "show")
        (azure--browser-selection-type 'command)
        (azure--browser-command-details '(:name "show"))
        (azure--browser-builder-arguments '((:name "--name")))
        (azure--browser-builder-values '(("--name" . "my-vm"))))
    (cl-letf (((symbol-function 'azure-browser-refresh) #'ignore))
      (azure-browser--navigate "create")
      (should (equal azure--browser-path '("vm" "create")))
      (should-not azure--browser-selected-command)
      (should-not azure--browser-selection-type)
      (should-not azure--browser-command-details)
      (should-not azure--browser-builder-arguments)
      (should-not azure--browser-builder-values))))

(ert-deftest azure-browser-test-back-clears-details ()
  "Going back in details mode returns to navigation without moving up."
  (let ((azure--browser-path '("vm"))
        (azure--browser-selected-command "create")
        (azure--browser-selection-type 'command)
        (azure--browser-command-details '(:name "create"))
        (azure--browser-builder-arguments '((:name "--name")))
        (azure--browser-builder-values '(("--name" . "my-vm")))
        (refreshes 0))
    (cl-letf (((symbol-function 'azure-browser-refresh)
               (lambda () (cl-incf refreshes))))
      (azure-browser-back)
      (should (equal azure--browser-path '("vm")))
      (should-not azure--browser-selected-command)
      (should-not azure--browser-selection-type)
      (should-not azure--browser-command-details)
      (should-not azure--browser-builder-arguments)
      (should-not azure--browser-builder-values)
      (should (= refreshes 1)))))

(ert-deftest azure-browser-test-reset-clears-selection ()
  "Resetting clears both the path and the selection."
  (let ((azure--browser-path '("vm"))
        (azure--browser-selected-command "create")
        (azure--browser-selection-type 'command)
        (azure--browser-command-details '(:name "create"))
        (azure--browser-builder-arguments '((:name "--name")))
        (azure--browser-builder-values '(("--name" . "my-vm"))))
    (cl-letf (((symbol-function 'azure-browser-refresh) #'ignore))
      (azure-browser-reset)
      (should-not azure--browser-path)
      (should-not azure--browser-selected-command)
      (should-not azure--browser-selection-type)
      (should-not azure--browser-command-details)
      (should-not azure--browser-builder-arguments)
      (should-not azure--browser-builder-values))))

(ert-deftest azure-browser-test-refresh-reloads-details ()
  "Refresh reloads and renders details while in details mode."
  (let ((azure--browser-selection-type 'command)
        (azure--browser-selected-command "create")
        (azure--browser-command-details nil)
        (azure--browser-data nil)
        (detail-loads 0)
        (detail-renders 0))
    (cl-letf (((symbol-function 'azure-browser--load)
               (lambda () (error "navigation load should not run")))
              ((symbol-function 'azure-browser--load-details)
               (lambda ()
                 (cl-incf detail-loads)
                 (setq azure--browser-command-details '(:name "create"))))
              ((symbol-function 'azure-browser--render-command-details)
               (lambda () (cl-incf detail-renders))))
      (azure-browser--refresh)
      (should (= detail-loads 1))
      (should (= detail-renders 1))
      (should (equal azure--browser-command-details '(:name "create"))))))

(ert-deftest azure-browser-test-refresh-skips-details-in-navigation ()
  "Refresh does not load details in navigation mode."
  (let ((azure--browser-selection-type nil)
        (azure--browser-data nil)
        (detail-loads 0))
    (cl-letf (((symbol-function 'azure-browser--load) #'ignore)
              ((symbol-function 'azure-browser--load-details)
               (lambda () (cl-incf detail-loads)))
              ((symbol-function 'azure-browser--render) #'ignore))
      (azure-browser--refresh)
      (should (= detail-loads 0)))))


;;;; UI/rendering layer

(ert-deftest azure-browser-test-entries ()
  "Convert parsed items into tabulated-list entries."
  (should (equal (azure-browser--entries '(("vm" "Virtual machines")
                                           ("account" "Subscriptions")))
                 '(("vm" ["vm" "Virtual machines"])
                   ("account" ["account" "Subscriptions"])))))

(ert-deftest azure-browser-test-entries-highlight ()
  "Apply FACE only to the first column when requested."
  (let* ((entries (azure-browser--entries
                   '(("vm" "Virtual machines"))
                   'font-lock-keyword-face))
         (row (cadr (car entries))))
    (should (eq (get-text-property 0 'face (aref row 0))
                'font-lock-keyword-face))
    (should-not (get-text-property 0 'face (aref row 1)))))

(ert-deftest azure-browser-test-render-highlights-navigation-columns ()
  "Highlight subgroup and command names, but leave groups plain."
  (azure-test--with-killed-buffers '("*Azure Test Highlight*")
    (dolist (case '(("subgroups" . font-lock-keyword-face)
                    ("commands" . font-lock-keyword-face)
                    ("groups" . nil)))
      (let ((level (intern (car case)))
            (face (cdr case)))
        (azure-browser--render "*Azure Test Highlight*" level "Name"
                               '(("vm" "Virtual machines")))
        (with-current-buffer "*Azure Test Highlight*"
          (let ((cell (aref (cadr (car tabulated-list-entries)) 0)))
            (if face
                (should (eq (get-text-property 0 'face cell) face))
              (should-not (get-text-property 0 'face cell)))))))))

(ert-deftest azure-browser-test-render ()
  "Render items into a buffer with the expected format and level."
  (azure-test--with-killed-buffers '("*Azure Test Render*")
    (azure-browser--render "*Azure Test Render*" 'subgroups "Subgroup"
                           '(("vm" "Virtual machines")))
    (with-current-buffer "*Azure Test Render*"
      (should (derived-mode-p 'azure-browser-mode))
      (should (eq azure-browser--level 'subgroups))
      (should (equal tabulated-list-format
                     (vector '("Subgroup" 22 t) '("Description" 70 nil))))
      (should (equal tabulated-list-entries
                     '(("vm" ["vm" "Virtual machines"]))))
      (should (string-match-p "Virtual machines" (buffer-string))))))


;;;; Dynamic rendering (phase 4)

(ert-deftest azure-browser-test-argument-entries ()
  "Build argument rows with section labels, tags and descriptions."
  (let ((sections
         '((:section "Arguments"
            :entries ((:name "--name" :tags ("Required") :description "Name.")
                      (:name "--count" :tags nil :description "Count.")))
           (:section "Global Arguments"
            :entries ((:name "--output" :tags nil :description "Output.")))))
        (azure--browser-builder-arguments nil))
    (should (equal (azure-browser--argument-entries sections)
                   '(((section 0) ["Arguments" ""])
                     ((argument 1 "--name") ["   --name [Required]" "Name."])
                     ((argument 2 "--count") ["   --count" "Count."])
                     ((argument-spacer 3) ["" ""])
                     ((section 3) ["Global Arguments" ""])
                     ((argument 4 "--output") ["   --output" "Output."]))))))

(ert-deftest azure-browser-test-argument-entries-empty ()
  "Omit empty argument sections and placeholders."
  (let ((azure--browser-builder-arguments nil))
    (should-not (azure-browser--argument-entries nil))
    (should-not (azure-browser--argument-entries
                 '((:section "Arguments" :entries nil))))
    (should (equal (azure-browser--argument-entries
                    '((:section "Empty" :entries nil)
                      (:section "Arguments"
                       :entries ((:name "--name" :tags nil
                                  :description "Name.")))))
                   '(((section 0) ["Arguments" ""])
                     ((argument 1 "--name") ["   --name" "Name."]))))))

(ert-deftest azure-browser-test-argument-entries-highlight-active ()
  "Highlight active builder argument names with a builtin face."
  (let* ((active '(:name "--name" :tags ("Required") :description "Name."))
         (inactive '(:name "--image" :tags nil :description "Image."))
         (sections
          (list (list :section "Arguments"
                      :entries (list active inactive))))
         (azure--browser-builder-arguments (list active))
         (entries (azure-browser--argument-entries sections))
         (active-row (nth 1 entries))
         (inactive-row (nth 2 entries)))
    (should (eq (get-text-property 0 'face (aref (cadr active-row) 0))
                'font-lock-keyword-face))
    (should-not (get-text-property 0 'face (aref (cadr active-row) 1)))
    (should-not (get-text-property 0 'face (aref (cadr inactive-row) 0)))
    (should-not (get-text-property 0 'face (aref (cadr inactive-row) 1)))))

(ert-deftest azure-browser-test-argument-entries-highlight-required-and-selected ()
  "Highlight required arguments from the start and selected optionals."
  (let* ((required '(:name "--name" :tags ("Required") :description "Name."))
         (optional '(:name "--image" :tags nil :description "Image."))
         (sections
          (list (list :section "Arguments"
                      :entries (list required optional)))))
    (let* ((azure--browser-builder-arguments nil)
           (entries (azure-browser--argument-entries sections)))
      (should (eq (get-text-property
                   0 'face (aref (cadr (nth 1 entries)) 0))
                  'font-lock-keyword-face))
      (should-not (get-text-property
                   0 'face (aref (cadr (nth 2 entries)) 0))))

    (let* ((azure--browser-builder-arguments (list required optional))
           (entries (azure-browser--argument-entries sections)))
      (should (eq (get-text-property
                   0 'face (aref (cadr (nth 1 entries)) 0))
                  'font-lock-keyword-face))
      (should (eq (get-text-property
                   0 'face (aref (cadr (nth 2 entries)) 0))
                  'font-lock-keyword-face)))))

(ert-deftest azure-browser-test-example-entries ()
  "Build single-column example text and command rows."
  (should (equal (azure-browser--example-entries
                  '((:title "T1" :command "C1")
                    (:title "T2" :command "C2")))
                 '(((example 0) ["T1"])
                   ((command 0) ["   C1"])
                   ((example-spacer 1) [""])
                   ((example 1) ["T2"])
                   ((command 1) ["   C2"]))))
  (should-not (azure-browser--example-entries nil))
  (should (equal (azure-browser--example-entries
                  '((:title "" :command "C1")))
                 '(((command 0) ["   C1"])))))

(ert-deftest azure-browser-test-render-command-details ()
  "Render the builder, argument reference and examples into the buffers."
  (azure-test--with-killed-buffers
      (list azure-browser--groups-buffer
            azure-browser--subgroups-buffer
            azure-browser--commands-buffer)
    (let* ((argument '(:name "--name" :tags ("Required")
                       :description "Name."))
           (azure--browser-command-details
            (list :name "create"
                  :full-name "az vm create"
                  :description "Create a VM."
                  :arguments
                  (list (list :section "Arguments"
                              :entries (list argument)))
                  :examples
                  (list (list :title "Create."
                              :command "az vm create"))))
           (azure--browser-builder-arguments (list argument))
           (azure--browser-builder-values '(("--name" . "my-vm"))))
      (azure-browser--render-command-details)

      (with-current-buffer azure-browser--groups-buffer
        (should (eq azure-browser--level 'builder))
        (should (equal tabulated-list-format
                       (vector '("Argument" 35 nil)
                               '("Value" 65 nil))))
        (should (equal tabulated-list-entries
                       '(((builder-command) ["az vm create" ""])
                         ((builder-spacer) ["" ""])
                         ((builder-argument "--name")
                          ["   --name [Required]" "my-vm"]))))
        (should (string-match-p "az vm create" (buffer-string))))

      (with-current-buffer azure-browser--subgroups-buffer
        (should (eq azure-browser--level 'arguments))
        (should (equal tabulated-list-format
                       (vector '("Argument" 30 nil)
                               '("Description" 70 nil))))
        (should (equal tabulated-list-entries
                       '(((section 0) ["Arguments" ""])
                         ((argument 1 "--name")
                          ["   --name [Required]" "Name."]))))
        (should (eq (get-text-property
                     0 'face
                     (aref (cadr (nth 1 tabulated-list-entries)) 0))
                     'font-lock-keyword-face)))

       (with-current-buffer azure-browser--commands-buffer
        (should (eq azure-browser--level 'examples))
        (should (equal tabulated-list-format
                       (vector '("Example" 70 nil))))
        (should (equal tabulated-list-entries
                       '(((example 0) ["Create."])
                         ((command 0) ["   az vm create"]))))))))


;;;; Command builder

(ert-deftest azure-browser-test-builder-init-required ()
  "The builder starts with required arguments only."
  (let* ((required '(:name "--name -n" :tags ("Required")
                     :description "Name."))
         (optional '(:name "--image" :tags nil :description "Image."))
         (azure--browser-command-details
          (list :arguments
                (list (list :section "Arguments"
                            :entries (list optional required))))))
    (azure-browser--builder-init)
    (should (equal azure--browser-builder-arguments (list required)))
    (should-not azure--browser-builder-values)))

(ert-deftest azure-browser-test-builder-reconcile ()
  "Reconcile keeps required and selected arguments and prunes values."
  (let* ((required '(:name "--name -n" :tags ("Required")
                     :description "Name."))
         (optional '(:name "--image" :tags nil :description "Image."))
         (missing '(:name "--gone" :tags nil :description "Gone."))
         (azure--browser-command-details
          (list :arguments
                (list (list :section "Arguments"
                            :entries (list optional required)))))
         (azure--browser-builder-arguments (list required optional missing))
         (azure--browser-builder-values
          '(("--name" . "my-vm")
            ("--image" . "Ubuntu")
            ("--gone" . "x"))))
    (azure-browser--builder-reconcile)
    (should (equal (mapcar #'azure-browser--argument-primary-name
                           azure--browser-builder-arguments)
                   '("--name" "--image")))
    (should (equal azure--browser-builder-values
                   '(("--name" . "my-vm")
                     ("--image" . "Ubuntu"))))))

(ert-deftest azure-browser-test-builder-entries ()
  "Builder entries include command, spacer, arguments and values."
  (let* ((required '(:name "--name -n" :tags ("Required")
                     :description "Name."))
         (optional '(:name "--image" :tags nil :description "Image."))
         (azure--browser-command-details '(:full-name "az vm create"))
         (azure--browser-builder-arguments (list required optional))
         (azure--browser-builder-values
          '(("--name" . "my-vm")
            ("--image" . "Ubuntu 22.04"))))
    (should (equal (azure-browser--builder-entries)
                   '(((builder-command) ["az vm create" ""])
                     ((builder-spacer) ["" ""])
                     ((builder-argument "--name")
                      ["   --name -n [Required]" "my-vm"])
                     ((builder-argument "--image")
                      ["   --image" "Ubuntu 22.04"]))))))

(ert-deftest azure-browser-test-builder-command-string ()
  "Build the command with shell-quoted values and valueless flags."
  (let* ((required '(:name "--name -n" :tags ("Required")
                     :description "Name."))
         (image '(:name "--image" :tags nil :description "Image."))
         (flag '(:name "--no-wait" :tags nil :description "Wait."))
         (azure--browser-command-details '(:full-name "az vm create"))
         (azure--browser-builder-arguments (list required image flag))
         (azure--browser-builder-values
          '(("--name" . "my vm")
            ("--image" . "Ubuntu 22.04"))))
    (should (equal (azure-browser--builder-command-string)
                   (concat "az vm create --name "
                           (shell-quote-argument "my vm")
                           " --image "
                           (shell-quote-argument "Ubuntu 22.04")
                           " --no-wait")))))

(ert-deftest azure-browser-test-builder-edit-value ()
  "Editing a builder value prompts and stores the result."
  (azure-test--with-killed-buffers (list azure-browser--groups-buffer)
    (let* ((required '(:name "--name -n" :tags ("Required")
                       :description "Name."))
           (azure--browser-command-details
            (list :full-name "az vm create"
                  :arguments
                  (list (list :section "Arguments"
                              :entries (list required)))))
           (azure--browser-builder-arguments (list required))
           (azure--browser-builder-values nil)
           prompt)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (text &optional initial _input)
                   (setq prompt (list text initial))
                   "my-vm")))
        (should (equal (azure-browser--builder-edit-value "--name")
                       "my-vm")))
      (should (equal (cdr (assoc "--name" azure--browser-builder-values))
                     "my-vm"))
      (should (string-match-p "Value for --name -n \\[Required\\]"
                              (car prompt))))))

(ert-deftest azure-browser-test-builder-select-reference ()
  "Selecting optional arguments toggles them; required ones only edit."
  (let* ((required '(:name "--name -n" :tags ("Required")
                     :description "Name."))
         (optional '(:name "--image" :tags nil :description "Image."))
         (azure--browser-command-details
          (list :arguments
                (list (list :section "Arguments"
                            :entries (list required optional)))))
         (azure--browser-builder-arguments (list required))
         (azure--browser-builder-values nil)
         (argument-renders 0)
         message-text)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Ubuntu"))
              ((symbol-function 'azure-browser--render-builder) #'ignore)
              ((symbol-function 'azure-browser--render-arguments-reference)
               (lambda () (cl-incf argument-renders)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq message-text (apply #'format fmt args)))))
      (azure-browser--builder-select-reference "--image")
      (should (azure-browser--builder-contains-p "--image"))
      (should (equal (azure-browser--builder-value "--image") "Ubuntu"))
      (should (= argument-renders 1))
      (azure-browser--builder-select-reference "--image")
      (should-not (azure-browser--builder-contains-p "--image"))
      (should (equal message-text "Removed --image"))
      (should (= argument-renders 2))
      (azure-browser--builder-select-reference "--name")
      (should (azure-browser--builder-contains-p "--name"))
      (should (equal (azure-browser--builder-value "--name") "Ubuntu"))
      (should (= argument-renders 2)))))

(ert-deftest azure-browser-test-builder-select-reference-abort ()
  "Aborting the value prompt leaves optional arguments out of the builder."
  (let* ((optional '(:name "--image" :tags nil :description "Image."))
         (azure--browser-command-details
          (list :arguments
                (list (list :section "Arguments"
                            :entries (list optional)))))
         (azure--browser-builder-arguments nil)
         (azure--browser-builder-values nil)
         (argument-renders 0)
         (builder-renders 0))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) (signal 'quit nil)))
              ((symbol-function 'azure-browser--render-builder)
               (lambda () (cl-incf builder-renders)))
              ((symbol-function 'azure-browser--render-arguments-reference)
               (lambda () (cl-incf argument-renders))))
      (should (condition-case nil
                  (progn
                    (azure-browser--builder-select-reference "--image")
                    nil)
                (quit t)))
      (should-not (azure-browser--builder-contains-p "--image"))
      (should-not (assoc "--image" azure--browser-builder-values))
      (should (= builder-renders 0))
      (should (= argument-renders 0)))))

(ert-deftest azure-browser-test-select-builder-argument ()
  "RET on a builder argument edits its value."
  (let ((azure-browser--level 'builder)
        edited)
    (cl-letf (((symbol-function 'tabulated-list-get-id)
               (lambda () '(builder-argument "--name")))
              ((symbol-function 'azure-browser--builder-edit-value)
               (lambda (primary) (setq edited primary))))
      (azure-browser-select)
      (should (equal edited "--name")))))

(ert-deftest azure-browser-test-select-reference-argument ()
  "RET on an argument reference delegates to the builder toggle."
  (let ((azure-browser--level 'arguments)
        selected)
    (cl-letf (((symbol-function 'tabulated-list-get-id)
               (lambda () '(argument 3 "--image")))
              ((symbol-function 'azure-browser--builder-select-reference)
               (lambda (primary) (setq selected primary))))
      (azure-browser-select)
      (should (equal selected "--image")))))

(ert-deftest azure-browser-test-select-spacer ()
  "RET on a spacer row is a no-op with a message."
  (let ((azure-browser--level 'arguments)
        (called nil)
        message-text)
    (cl-letf (((symbol-function 'tabulated-list-get-id)
               (lambda () '(argument-spacer 3)))
              ((symbol-function 'azure-browser--builder-select-reference)
               (lambda (_primary) (setq called t)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq message-text (apply #'format fmt args)))))
      (azure-browser-select)
      (should-not called)
      (should (equal message-text "No action for this row")))))

(ert-deftest azure-browser-test-remove-argument ()
  "d removes optional builder arguments but not required ones."
  (let* ((optional '(:name "--image" :tags nil :description "Image."))
         (required '(:name "--name" :tags ("Required") :description "Name."))
         (azure--browser-command-details
          (list :arguments
                (list (list :section "Arguments"
                            :entries (list required optional)))))
         (azure--browser-builder-arguments (list required optional))
         (azure--browser-builder-values '(("--image" . "Ubuntu")))
         (azure-browser--level 'builder)
         (argument-renders 0))
    (cl-letf (((symbol-function 'tabulated-list-get-id)
               (lambda () '(builder-argument "--image")))
              ((symbol-function 'azure-browser--render-builder) #'ignore)
              ((symbol-function 'azure-browser--render-arguments-reference)
               (lambda () (cl-incf argument-renders)))
              ((symbol-function 'message) #'ignore))
      (azure-browser-remove-argument)
      (should-not (azure-browser--builder-contains-p "--image"))
      (should (= argument-renders 1)))
    (cl-letf (((symbol-function 'tabulated-list-get-id)
               (lambda () '(builder-argument "--name")))
              ((symbol-function 'azure-browser--render-builder) #'ignore)
              ((symbol-function 'azure-browser--render-arguments-reference)
               (lambda () (cl-incf argument-renders))))
      (should-error (azure-browser-remove-argument) :type 'user-error)
      (should (azure-browser--builder-contains-p "--name"))
      (should (= argument-renders 1)))))

(ert-deftest azure-browser-test-copy-command ()
  "c copies and shows the command under construction."
  (let* ((required '(:name "--name -n" :tags ("Required")
                     :description "Name."))
         (azure--browser-command-details '(:full-name "az vm create"))
         (azure--browser-builder-arguments (list required))
         (azure--browser-builder-values '(("--name" . "my-vm")))
         (azure-browser--level 'builder)
         copied
         message-text)
    (cl-letf (((symbol-function 'kill-new)
               (lambda (string) (setq copied string)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (setq message-text (apply #'format fmt args)))))
      (should (equal (azure-browser-copy-command)
                     "az vm create --name my-vm")))
    (should (equal copied "az vm create --name my-vm"))
    (should (equal message-text "az vm create --name my-vm"))))

(ert-deftest azure-browser-test-execute-command ()
  "Execute the built command and show output in the output buffer."
  (azure-test--with-killed-buffers (list azure-browser--output-buffer)
    (let* ((required '(:name "--name -n" :tags ("Required")
                       :description "Name."))
           (azure--browser-command-details '(:full-name "az vm create"))
           (azure--browser-builder-arguments (list required))
           (azure--browser-builder-values '(("--name" . "my-vm")))
           (azure-browser--level 'builder)
           (call-args nil))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &optional _infile _destination _display
                                  &rest args)
                   (setq call-args (cons program args))
                   (insert "fake output\n")
                   0))
                ((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (should (eq (azure-browser-execute-command) 0))
        (should (equal call-args
                       '("sh" "-c" "az vm create --name my-vm 2>&1")))
        (with-current-buffer azure-browser--output-buffer
          (should (string-match-p
                   "Command: az vm create --name my-vm" (buffer-string)))
          (should (string-match-p "fake output" (buffer-string)))
          (should (string-match-p "Exit status: 0" (buffer-string))))))))

(ert-deftest azure-browser-test-execute-command-failure ()
  "Show command errors and non-zero exit status."
  (azure-test--with-killed-buffers (list azure-browser--output-buffer)
    (let ((azure-browser--level 'builder)
          (azure--browser-command-details '(:full-name "az vm create"))
          (azure--browser-builder-arguments nil)
          (azure--browser-builder-values nil))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (&rest _)
                   (insert "boom\n")
                   1))
                ((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (should (eq (azure-browser-execute-command) 1))
        (with-current-buffer azure-browser--output-buffer
          (should (string-match-p "boom" (buffer-string)))
          (should (string-match-p "Exit status: 1" (buffer-string))))))))

(ert-deftest azure-browser-test-execute-command-from-detail-buffer ()
  "Execute the built command from the arguments or examples buffers."
  (azure-test--with-killed-buffers (list azure-browser--output-buffer)
    (let* ((required '(:name "--name -n" :tags ("Required")
                       :description "Name."))
           (azure--browser-command-details '(:full-name "az vm create"))
           (azure--browser-builder-arguments (list required))
           (azure--browser-builder-values '(("--name" . "my-vm")))
           (azure-browser--level 'arguments)
           (call-args nil))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &optional _infile _destination _display
                                  &rest args)
                   (setq call-args (cons program args))
                   0))
                ((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (should (eq (azure-browser-execute-command) 0))
        (should (equal call-args
                       '("sh" "-c" "az vm create --name my-vm 2>&1")))))))

(ert-deftest azure-browser-test-execute-command-in-navigation ()
  "Execute the current Azure context outside the builder."
  (azure-test--with-killed-buffers (list azure-browser--output-buffer)
    (let ((azure-browser--level 'commands)
          (azure--browser-path '("vm"))
          (azure--browser-command-details nil)
          (azure--browser-builder-arguments nil)
          (azure--browser-builder-values nil)
          (call-args nil))
      (cl-letf (((symbol-function 'call-process)
                 (lambda (program &optional _infile _destination _display
                                  &rest args)
                   (setq call-args (cons program args))
                   0))
                ((symbol-function 'pop-to-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (should (eq (azure-browser-execute-command) 0))
        (should (equal call-args '("sh" "-c" "az vm 2>&1")))))))

(ert-deftest azure-browser-test-refresh-dispatches-by-mode ()
  "Refresh chooses navigation or details rendering."
  (let ((azure--browser-selection-type 'command)
        (detail-refreshes 0))
    (cl-letf (((symbol-function 'azure-browser--refresh-details)
               (lambda () (cl-incf detail-refreshes)))
              ((symbol-function 'azure-browser--refresh-navigation)
               (lambda () (error "navigation should not run"))))
      (azure-browser--refresh)
      (should (= detail-refreshes 1))))
  (let ((azure--browser-selection-type nil)
        (navigation-refreshes 0))
    (cl-letf (((symbol-function 'azure-browser--refresh-navigation)
               (lambda () (cl-incf navigation-refreshes)))
              ((symbol-function 'azure-browser--refresh-details)
               (lambda () (error "details should not run"))))
      (azure-browser--refresh)
      (should (= navigation-refreshes 1)))))

(ert-deftest azure-browser-test-refresh-renders-all-buffers ()
  "Refresh loads data and renders groups, subgroups and commands."
  (let (calls)
    (cl-letf (((symbol-function 'azure-browser--load)
               (lambda ()
                 (setq azure--browser-data
                       '(:groups (("g" "Group"))
                         :subgroups (("s" "Sub"))
                         :commands (("c" "Cmd"))))))
              ((symbol-function 'azure-browser--render)
               (lambda (buffer level title items)
                 (push (list buffer level title items) calls))))
      (azure-browser--refresh)
      (setq calls (nreverse calls))
      (should (equal (mapcar #'car calls)
                     (list azure-browser--groups-buffer
                           azure-browser--subgroups-buffer
                           azure-browser--commands-buffer)))
      (should (equal (mapcar #'cadr calls) '(groups subgroups commands)))
      (should (equal (cadddr (nth 2 calls)) '(("c" "Cmd")))))))

(ert-deftest azure-browser-test-refresh-groups-fallback ()
  "Use the current context when no groups are returned."
  (let ((azure--browser-path '("vm"))
        calls)
    (cl-letf (((symbol-function 'azure-browser--load)
               (lambda () (setq azure--browser-data '(:groups nil))))
              ((symbol-function 'azure-browser--render)
                (lambda (buffer _level _title items)
                  (push (list buffer items) calls))))
      (azure-browser--refresh)
      (let ((groups-call (cl-find-if (lambda (c)
                                       (equal (car c) azure-browser--groups-buffer))
                                     calls)))
        (should (equal (cadr groups-call) '(("az vm" ""))))))))

(ert-deftest azure-browser-test-refresh-reports-context ()
  "A successful refresh reports the current context."
  (let ((azure--browser-path '("vm"))
        message-text)
    (cl-letf (((symbol-function 'azure-browser--refresh) #'ignore)
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq message-text (apply #'format fmt args)))))
      (azure-browser-refresh)
      (should (string-match-p "az vm" message-text)))))

(ert-deftest azure-browser-test-refresh-reports-errors ()
  "A failing refresh is reported without signaling."
  (let (message-text)
    (cl-letf (((symbol-function 'azure-browser--refresh)
               (lambda () (error "boom")))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq message-text (apply #'format fmt args)))))
      (should-not (condition-case nil
                      (progn (azure-browser-refresh) nil)
                    (error t)))
      (should (string-match-p "Azure browser error: boom" message-text)))))


;;;; Selection/actions

(ert-deftest azure-browser-test-select-no-entry ()
  "Selecting with no entry signals a user error."
  (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () nil)))
    (should-error (azure-browser-select) :type 'user-error)))

(ert-deftest azure-browser-test-select-subgroup-navigates ()
  "Selecting a subgroup navigates into it."
  (let ((azure-browser--level 'subgroups)
        selected)
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () "vm"))
              ((symbol-function 'azure-browser--navigate)
               (lambda (entry) (setq selected entry))))
      (azure-browser-select)
      (should (equal selected "vm")))))

(ert-deftest azure-browser-test-select-command-selects ()
  "Selecting a command delegates to the selection model."
  (let ((azure-browser--level 'commands)
        selected)
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () "create"))
              ((symbol-function 'azure-browser--select-command)
               (lambda (entry) (setq selected entry))))
      (azure-browser-select)
      (should (equal selected "create")))))

(ert-deftest azure-browser-test-select-group-messages ()
  "Selecting a group reports the current context."
  (let ((azure-browser--level 'groups)
        (azure--browser-path '("vm"))
        message-text)
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () "g"))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq message-text (apply #'format fmt args)))))
      (azure-browser-select)
      (should (string-match-p "az vm" message-text)))))

(ert-deftest azure-browser-test-select-unknown-level ()
  "Selecting in an unknown buffer signals a user error."
  (let ((azure-browser--level 'bogus))
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () "x")))
      (should-error (azure-browser-select) :type 'user-error))))

(ert-deftest azure-browser-test-show-help ()
  "Display help for a command in the current context."
  (let ((azure--browser-path '("vm" "create"))
        captured
        content)
    (azure-test--with-killed-buffers (list azure-browser--help-buffer)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (_program _infile _destination _display &rest args)
                   (setq captured args)
                   (insert "usage: az vm create")
                   0))
                ((symbol-function 'pop-to-buffer) (lambda (&rest _) nil)))
        (azure-browser-show-help "show")
        (with-current-buffer azure-browser--help-buffer
          (setq content (buffer-substring-no-properties (point-min) (point-max)))
          (should view-mode)))
      (should (equal captured '("vm" "create" "show" "--help")))
      (should (equal content "usage: az vm create")))))

(ert-deftest azure-browser-test-show-help-failure ()
  "Displaying help signals when the CLI command fails."
  (let ((azure--browser-path '("vm")))
    (azure-test--with-killed-buffers (list azure-browser--help-buffer)
      (cl-letf (((symbol-function 'call-process)
                 (lambda (&rest _) 1))
                ((symbol-function 'pop-to-buffer) (lambda (&rest _) nil)))
        (should-error (azure-browser-show-help "create") :type 'error)))))


(ert-deftest azure-browser-test-raw-help-selected-command ()
  "Raw help uses the command selected in details mode."
  (let ((azure--browser-selected-command "create")
        shown)
    (cl-letf (((symbol-function 'azure-browser-show-help)
               (lambda (command) (setq shown command))))
      (azure-browser-raw-help)
      (should (equal shown "create")))))

(ert-deftest azure-browser-test-raw-help-navigation-command ()
  "Raw help uses the selected command in the navigation command buffer."
  (let ((azure--browser-selected-command nil)
        (azure-browser--level 'commands)
        shown)
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () "show"))
              ((symbol-function 'azure-browser-show-help)
               (lambda (command) (setq shown command))))
      (azure-browser-raw-help)
      (should (equal shown "show")))))

(ert-deftest azure-browser-test-raw-help-no-command ()
  "Raw help without a command signals a user error."
  (let ((azure--browser-selected-command nil)
        (azure-browser--level 'subgroups))
    (should-error (azure-browser-raw-help) :type 'user-error)))


;;;; Entry point and mode

(ert-deftest azure-browser-test-browser-error ()
  "Starting the browser signals a user error when refresh fails."
  (cl-letf (((symbol-function 'azure-browser--refresh)
             (lambda () (error "no az"))))
    (should-error (azure-browser) :type 'user-error)))

(ert-deftest azure-browser-test-browser-opens-buffers ()
  "Starting the browser resets the path and opens the three buffers."
  (azure-test--with-killed-buffers
      (list azure-browser--groups-buffer
            azure-browser--subgroups-buffer
            azure-browser--commands-buffer)
    (let ((azure--browser-path '("vm"))
          (azure--browser-selected-command "create")
          (azure--browser-selection-type 'command)
          (azure--browser-command-details '(:name "create")))
      (cl-letf (((symbol-function 'azure-browser--refresh) #'ignore)
                ((symbol-function 'delete-other-windows) (lambda (&rest _) nil))
                ((symbol-function 'split-window-below)
                 (lambda (&optional _ _) (selected-window)))
                ((symbol-function 'split-window-right)
                 (lambda (&optional _ _) (selected-window)))
                ((symbol-function 'set-window-buffer) (lambda (&rest _) nil))
                ((symbol-function 'select-window) (lambda (&rest _) nil))
                ((symbol-function 'get-buffer-window)
                 (lambda (&rest _) (selected-window))))
        (azure-browser)
        (should-not azure--browser-path)
        (should-not azure--browser-selected-command)
        (should-not azure--browser-selection-type)
        (should-not azure--browser-command-details)
        (should (get-buffer azure-browser--groups-buffer))
        (should (get-buffer azure-browser--subgroups-buffer))
        (should (get-buffer azure-browser--commands-buffer))))))

(ert-deftest azure-browser-test-mode ()
  "The browser mode derives from tabulated-list-mode and sets display options."
  (with-temp-buffer
    (azure-browser-mode)
    (should (derived-mode-p 'tabulated-list-mode))
    (should (= tabulated-list-padding 2))
    (should-not tabulated-list-sort-key)
    (should truncate-lines)))

(ert-deftest azure-browser-test-keymap ()
  "The browser keymap binds its navigation and refresh commands."
  (should (keymapp azure-browser-mode-map))
  (should (eq (lookup-key azure-browser-mode-map (kbd "RET"))
              #'azure-browser-select))
  (should (eq (lookup-key azure-browser-mode-map (kbd "g"))
              #'azure-browser-refresh))
  (should (eq (lookup-key azure-browser-mode-map (kbd "h"))
              #'azure-browser-raw-help))
  (should (eq (lookup-key azure-browser-mode-map (kbd "c"))
              #'azure-browser-copy-command))
  (should (eq (lookup-key azure-browser-mode-map (kbd "C-c C-c"))
              #'azure-browser-execute-command))
  (should (eq (lookup-key azure-browser-mode-map (kbd "d"))
              #'azure-browser-remove-argument))
  (should (eq (lookup-key azure-browser-mode-map (kbd "q"))
              #'quit-window))
  (should (eq (lookup-key azure-browser-mode-map (kbd "C-c C-b"))
              #'azure-browser-back))
  (should (eq (lookup-key azure-browser-mode-map (kbd "C-c C-r"))
              #'azure-browser-reset)))

(provide 'azure-browser-test)
;;; azure-browser-test.el ends here
