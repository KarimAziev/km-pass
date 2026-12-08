;;; km-pass.el --- A modern interface for pass -*- lexical-binding: t; -*-

;; Copyright (C) 2023-2026 Karim Aziiev <karim.aziiev@gmail.com>

;; Author: Karim Aziiev <karim.aziiev@gmail.com>
;; URL: https://github.com/KarimAziev/km-pass
;; Version: 0.2.0
;; Keywords: tools, pass, password, otp
;; Package-Requires: ((emacs "28.1") (transient "0.4.3"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; km-pass is an opinionated Emacs interface for the standard Unix password
;; manager.  It invokes the `pass' and `pass-otp' command-line tools directly;
;; it does not depend on the password-store.el, password-store-otp.el, or
;; pass.el Emacs packages.
;;
;; The main entry point, `km-pass', opens an entry browser.  The command
;; `km-pass-transient' provides the same operations from anywhere.  OTP setup
;; is optimized for a screenshot workflow: recent images are shown through
;; completion with a live preview and the selected QR code is imported into an
;; entry chosen before the image prompt.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'url-parse)
(require 'url-util)

(declare-function auth-source-forget-all-cached "auth-source")
(declare-function auth-source-pass-enable "auth-source-pass")

(defgroup km-pass nil
  "A modern Emacs interface for the standard Unix password manager."
  :group 'tools
  :prefix "km-pass-")

(defface km-pass-title-face
  '((t :inherit variable-pitch :height 1.3 :weight bold))
  "Face used for titles in `km-pass' buffers."
  :group 'km-pass)

(defface km-pass-section-face
  '((t :inherit font-lock-function-name-face :weight bold))
  "Face used for section headings in `km-pass' buffers."
  :group 'km-pass)

(defface km-pass-diagnostic-label-face
  '((t :inherit font-lock-keyword-face))
  "Face used for labels in `km-pass-doctor'."
  :group 'km-pass)

(defface km-pass-diagnostic-value-face
  '((t :inherit font-lock-string-face))
  "Face used for ordinary values in `km-pass-doctor'."
  :group 'km-pass)

(defcustom km-pass-program "pass"
  "The pass executable used by `km-pass'."
  :type 'string
  :group 'km-pass)

(defcustom km-pass-zbarimg-program "zbarimg"
  "The zbarimg executable used to decode OTP QR images."
  :type 'string
  :group 'km-pass)

(defcustom km-pass-store-directory nil
  "Password-store directory, or nil to discover it automatically.

When nil, use PASSWORD_STORE_DIR and then ~/.password-store."
  :type '(choice (const :tag "Discover automatically" nil)
                 directory)
  :group 'km-pass)

(defcustom km-pass-user-fields '("login" "user" "username" "email")
  "Field names considered usernames, in priority order."
  :type '(repeat (string :tag "Field name"))
  :group 'km-pass)

(defcustom km-pass-url-fields '("url" "website" "site" "location")
  "Field names considered URLs, in priority order."
  :type '(repeat (string :tag "Field name"))
  :group 'km-pass)

(defcustom km-pass-password-length 32
  "Default length for generated passwords."
  :type 'integer
  :group 'km-pass)

(defcustom km-pass-clipboard-timeout 45
  "Seconds before `km-pass' clears a copied sensitive value.

Set this to nil or zero to disable automatic clearing."
  :type '(choice (const :tag "Do not clear automatically" nil)
          (integer :tag "Seconds"))
  :group 'km-pass)

(defcustom km-pass-screenshot-directories nil
  "Directories searched for recent OTP screenshots.

When nil, `km-pass' discovers the configured macOS screenshot directory.  On
GNU/Linux it searches the XDG pictures and desktop directories, including a
Screenshots subdirectory.  Conventional desktop and pictures directories are
used as fallbacks."
  :type '(repeat directory)
  :group 'km-pass)

(defcustom km-pass-screenshot-file-extensions
  '("png" "jpg" "jpeg" "webp")
  "Image extensions offered by screenshot completion."
  :type '(repeat (string :tag "Extension"))
  :group 'km-pass)

(defcustom km-pass-screenshot-max-age (* 7 24 60 60)
  "Maximum age in seconds for images offered as recent screenshots.

Set this to nil to include images regardless of age."
  :type '(choice (const :tag "No age limit" nil)
                 (integer :tag "Seconds"))
  :group 'km-pass)

(defcustom km-pass-imported-screenshot-action 'ask
  "What to do with a screenshot after a successful OTP import."
  :type '(choice (const :tag "Keep it" keep)
                 (const :tag "Ask after import" ask)
                 (const :tag "Move it to Trash" trash)
                 (const :tag "Delete it permanently" delete))
  :group 'km-pass)

(defcustom km-pass-preview-delay 0.12
  "Idle delay in seconds before previewing a completion candidate."
  :type 'number
  :group 'km-pass)

(defcustom km-pass-copy-otp-after-import nil
  "Whether to offer to copy the current OTP after an import."
  :type 'boolean
  :group 'km-pass)

(defcustom km-pass-entry-template
  "\nuser: \nurl: \nnotes: \n"
  "Text inserted after the password when creating an entry manually."
  :type 'string
  :group 'km-pass)

(defvar km-pass-entry-history nil)
(defvar km-pass-screenshot-history nil)
(defvar-local km-pass-current-entry nil
  "The entry owned by the current dedicated `km-pass' buffer.")


(defun km-pass--entry-header-line ()
  "Return a header line displaying `km-pass-current-entry'."
  (concat
   " "
   (propertize "km-pass" 'face 'font-lock-keyword-face)
   " — "
   (propertize (or km-pass-current-entry "no entry") 'face 'bold)
   (if (derived-mode-p 'km-pass-edit-mode)
       (substitute-command-keys
        "   \\[km-pass-edit-save] saves; \\[km-pass-edit-cancel] cancels")
     "")))
(defvar km-pass--clipboard-cell nil)
(defvar km-pass--clipboard-value nil)
(defvar km-pass--clipboard-timer nil)
(defvar km-pass--preview-timer nil)
(defvar km-pass--preview-buffer-name "*km-pass image preview*")

(cl-defstruct (km-pass-process-result
               (:constructor km-pass-process-result-create))
  "The result of an external km-pass process."
  status stdout stderr)

(cl-defstruct (km-pass-entry-data
               (:constructor km-pass-entry-data-create))
  "Parsed plaintext data for one password-store entry."
  secret fields lines otp-uris)

(defun km-pass--store-directory ()
  "Return the expanded password-store directory."
  (file-name-as-directory
   (expand-file-name
    (or km-pass-store-directory
        (getenv "PASSWORD_STORE_DIR")
        "~/.password-store"))))

;;;###autoload
(defun km-pass-auth-source-enable ()
  "Expose the password store used by `km-pass' through `auth-source'.

This uses the `auth-source-pass' backend bundled with Emacs and points it at
the directory resolved from `km-pass-store-directory'.  Enabling the backend
also forgets existing `auth-source' cache entries so earlier failed searches
do not hide credentials from the newly enabled store."
  (interactive)
  (require 'auth-source-pass)
  (set-default 'auth-source-pass-filename (km-pass--store-directory))
  (auth-source-pass-enable)
  (when (called-interactively-p 'interactive)
    (message "Enabled auth-source for %s" (km-pass--store-directory))))

(defun km-pass-auth-source-enabled-p ()
  "Return non-nil when `auth-source-pass' uses the `km-pass' store."
  (and (featurep 'auth-source-pass)
       (boundp 'auth-sources)
       (memq 'password-store (symbol-value 'auth-sources))
       (boundp 'auth-source-pass-filename)
       (stringp (symbol-value 'auth-source-pass-filename))
       (equal (file-name-as-directory
               (expand-file-name
                (symbol-value 'auth-source-pass-filename)))
              (km-pass--store-directory))))

(defun km-pass--auth-source-forget-cache ()
  "Forget cached authentication results for the enabled `km-pass' store."
  (when (km-pass-auth-source-enabled-p)
    (auth-source-forget-all-cached)))

(defun km-pass--program-candidates (program)
  "Return plausible executable paths for PROGRAM."
  (let ((fallback-directories
         (pcase system-type
           ('darwin
            '("/opt/homebrew/bin/" "/usr/local/bin/" "~/.local/bin/"
              "/usr/bin/" "/bin/"))
           ('gnu/linux
            '("~/.local/bin/" "/home/linuxbrew/.linuxbrew/bin/"
              "/usr/local/bin/" "/usr/bin/" "/bin/"))
           (_ '("~/.local/bin/" "/usr/local/bin/" "/usr/bin/" "/bin/")))))
    (delete-dups
     (delq nil
           (append
            (list program (executable-find program))
            (when (equal program (file-name-nondirectory program))
              (mapcar (lambda (directory)
                        (expand-file-name program directory))
                      fallback-directories)))))))

(defun km-pass--program-install-hint (program)
  "Return a platform-specific installation hint for PROGRAM."
  (cond
   ((equal program km-pass-zbarimg-program)
    (pcase system-type
      ('darwin "; with Homebrew, install it using `brew install zbar'")
      ('gnu/linux
       "; install the package providing zbarimg (often `zbar-tools' or `zbar')")
      (_ "")))
   ((equal program km-pass-program)
    (pcase system-type
      ('darwin "; with Homebrew, install it using `brew install pass'")
      ('gnu/linux
       "; install the `pass' package with your distribution's package manager")
      (_ "")))
   (t "")))

(defun km-pass--resolve-program (program &optional purpose)
  "Resolve PROGRAM to an executable or signal a useful error.

PURPOSE is a human-readable description used in the error message."
  (or (seq-find (lambda (candidate)
                  (and candidate
                       (or (and (file-name-absolute-p candidate)
                                (file-executable-p candidate))
                           (executable-find candidate))))
                (km-pass--program-candidates program))
      (user-error
       (concat "Cannot find %s%s.  Customize `%s'%s")
       program
       (if purpose (format " (%s)" purpose) "")
       (if (equal program km-pass-zbarimg-program)
           'km-pass-zbarimg-program
         'km-pass-program)
       (km-pass--program-install-hint program))))

(defun km-pass--call (program args &optional input)
  "Run PROGRAM with ARGS and optional standard INPUT.

Return a `km-pass-process-result'.  PROGRAM is resolved before execution.
No shell is involved."
  (let ((stdout-buffer (generate-new-buffer " *km-pass stdout*"))
        (stderr-buffer (generate-new-buffer " *km-pass stderr*"))
        process)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "km-pass-process"
                 :buffer stdout-buffer
                 :stderr stderr-buffer
                 :command (cons (km-pass--resolve-program program) args)
                 :connection-type 'pipe
                 :coding 'utf-8-unix
                 :sentinel #'ignore
                 :noquery t))
          (when input
            (process-send-string process input))
          (process-send-eof process)
          (while (process-live-p process)
            (accept-process-output process 0.1))
          (km-pass-process-result-create
           :status (process-exit-status process)
           :stdout (with-current-buffer stdout-buffer
                     (buffer-substring-no-properties (point-min) (point-max)))
           :stderr (with-current-buffer stderr-buffer
                     (buffer-substring-no-properties (point-min) (point-max)))))
      (when (and (processp process) (process-live-p process))
        (delete-process process))
      (kill-buffer stdout-buffer)
      (kill-buffer stderr-buffer))))

(defun km-pass--result-output (result)
  "Return the most useful diagnostic output from RESULT."
  (km-pass--redact-sensitive-output
   (string-trim
    (if (string-empty-p (km-pass-process-result-stderr result))
        (km-pass-process-result-stdout result)
      (km-pass-process-result-stderr result)))))

(defun km-pass--redact-sensitive-output (text)
  "Redact OTP seeds and URIs from diagnostic TEXT."
  (let ((redacted
         (replace-regexp-in-string
          "otpauth://[^[:space:]]+" "<redacted otpauth URI>" text t t)))
    (replace-regexp-in-string
     "\\bsecret=[^&[:space:]]+" "secret=<redacted>" redacted t t)))

(defun km-pass--ensure-success (result operation)
  "Return stdout from RESULT or signal an error describing OPERATION."
  (if (zerop (km-pass-process-result-status result))
      (km-pass-process-result-stdout result)
    (user-error "%s failed%s"
                operation
                (let ((output (km-pass--result-output result)))
                  (if (string-empty-p output) "" (format ": %s" output))))))

(defun km-pass--pass (args &optional input operation)
  "Run pass with ARGS and optional INPUT.

OPERATION describes the command in errors."
  (km-pass--ensure-success
   (km-pass--call km-pass-program args input)
   (or operation "pass operation")))

(defun km-pass-list-entries ()
  "Return all password-store entries without decrypting them."
  (let ((directory (km-pass--store-directory)))
    (if (not (file-directory-p directory))
        nil
      (sort
       (mapcar
        (lambda (file)
          (file-name-sans-extension (file-relative-name file directory)))
        (directory-files-recursively directory "\\.gpg\\'"))
       #'string-lessp))))

(defun km-pass-entry-exists-p (entry)
  "Return non-nil when password-store ENTRY exists."
  (file-exists-p
   (expand-file-name (concat entry ".gpg") (km-pass--store-directory))))

(defun km-pass--context-entry ()
  "Return the entry owned by the current dedicated `km-pass' buffer.

Ordinary buffers never inherit an entry from an earlier command."
  (cond
   ((derived-mode-p 'km-pass-mode)
    (tabulated-list-get-id))
   ((local-variable-p 'km-pass-current-entry)
    km-pass-current-entry)))

(defun km-pass--read-entry (&optional prompt require-match initial force-prompt)
  "Return an entry from context or prompt with PROMPT.

When REQUIRE-MATCH is non-nil, only existing entries are accepted.  INITIAL is
used as the initial minibuffer input for a new entry.  When FORCE-PROMPT or the
current prefix argument is non-nil, ignore any dedicated-buffer context."
  (or (and (not force-prompt)
           (not current-prefix-arg)
           (km-pass--context-entry))
      (let ((entry
             (completing-read (or prompt "Password entry: ")
                              (km-pass-list-entries)
                              nil require-match initial
                              'km-pass-entry-history)))
        (when (string-empty-p entry)
          (user-error "Entry name cannot be empty"))
        entry)))

(defun km-pass--show-entry (entry)
  "Return decrypted plaintext for ENTRY."
  (km-pass--pass (list "show" entry) nil
                 (format "Reading %s" entry)))

(defun km-pass-parse-entry (text)
  "Parse password-store plaintext TEXT into `km-pass-entry-data'."
  (let* ((all-lines (split-string text "\n" nil))
         (secret (or (car all-lines) ""))
         (lines (cdr all-lines))
         fields otp-uris)
    (dolist (line lines)
      (cond
       ((string-match-p "\\`[[:space:]]*otpauth://" line)
        (push (string-trim line) otp-uris))
       ((string-match "\\`\\([^:\n]+\\):[[:space:]]*\\(.*\\)\\'" line)
        (let ((name (string-trim (match-string 1 line)))
              (value (string-trim (match-string 2 line))))
          (push (cons name value) fields)
          (when (string-match-p "\\`otpauth://" value)
            (push value otp-uris))))))
    (km-pass-entry-data-create
     :secret secret
     :fields (nreverse fields)
     :lines lines
     :otp-uris (delete-dups (nreverse otp-uris)))))

(defun km-pass-read-entry-data (entry)
  "Read and parse password-store ENTRY."
  (km-pass-parse-entry (km-pass--show-entry entry)))

(defun km-pass--string-equal-ignore-case (left right)
  "Return non-nil when strings LEFT and RIGHT are equal ignoring case."
  (and (stringp left)
       (stringp right)
       (string-equal (downcase left) (downcase right))))

(defun km-pass--field (data names)
  "Return the first field in DATA matching one of NAMES."
  (seq-some
   (lambda (name)
     (seq-find (lambda (field)
                 (km-pass--string-equal-ignore-case name (car field)))
               (km-pass-entry-data-fields data)))
   names))

(defun km-pass-get-field (entry fields &optional noerror)
  "Return the first of FIELDS found in ENTRY.

FIELDS may be one name or a list of names.  When NOERROR is non-nil, return nil
instead of signaling when the entry or field cannot be read."
  (condition-case err
      (let* ((data (if (km-pass-entry-data-p entry)
                       entry
                     (km-pass-read-entry-data entry)))
             (names (if (listp fields) fields (list fields))))
        (if (memq 'secret names)
            (km-pass-entry-data-secret data)
          (cdr (km-pass--field data names))))
    (error
     (unless noerror
       (signal (car err) (cdr err))))))

(defun km-pass-get-secret (entry)
  "Return the password from ENTRY."
  (km-pass-entry-data-secret (km-pass-read-entry-data entry)))

(defun km-pass-get-user (entry)
  "Return the preferred username field from ENTRY."
  (cdr (km-pass--field (km-pass-read-entry-data entry) km-pass-user-fields)))

(defun km-pass--cancel-clipboard-timer ()
  "Cancel the active `km-pass' clipboard timer."
  (when (timerp km-pass--clipboard-timer)
    (cancel-timer km-pass--clipboard-timer))
  (setq km-pass--clipboard-timer nil))

(defun km-pass-clear-clipboard ()
  "Clear the sensitive `kill-ring' value most recently copied by `km-pass'."
  (interactive)
  (km-pass--cancel-clipboard-timer)
  (when (and (consp km-pass--clipboard-cell)
             (equal (car km-pass--clipboard-cell) km-pass--clipboard-value))
    (setcar km-pass--clipboard-cell "")
    (when (eq kill-ring-yank-pointer km-pass--clipboard-cell)
      (kill-new "")))
  (setq km-pass--clipboard-cell nil
        km-pass--clipboard-value nil))

(defun km-pass--copy-sensitive (value description)
  "Copy sensitive VALUE and arrange to clear it.

DESCRIPTION is safe text describing the value; it must not contain VALUE."
  (unless (and (stringp value) (not (string-empty-p value)))
    (user-error "No %s found" description))
  (km-pass-clear-clipboard)
  (kill-new value)
  (setq km-pass--clipboard-cell kill-ring-yank-pointer
        km-pass--clipboard-value value)
  (when (and (numberp km-pass-clipboard-timeout)
             (> km-pass-clipboard-timeout 0))
    (setq km-pass--clipboard-timer
          (run-at-time km-pass-clipboard-timeout nil
                       #'km-pass-clear-clipboard)))
  (message "Copied %s%s"
           description
           (if (and (numberp km-pass-clipboard-timeout)
                    (> km-pass-clipboard-timeout 0))
               (format "; clearing in %d seconds" km-pass-clipboard-timeout)
             ""))
  value)

;;;###autoload
(defun km-pass-copy-password (entry)
  "Copy the password from ENTRY and clear it automatically."
  (interactive
   (list (km-pass--read-entry "Copy password from: " t nil
                              current-prefix-arg)))
  (km-pass--copy-sensitive (km-pass-get-secret entry)
                           (format "password for %s" entry)))

;;;###autoload
(defun km-pass-copy-username (entry)
  "Copy the preferred username from ENTRY and clear it automatically."
  (interactive
   (list (km-pass--read-entry "Copy username from: " t nil
                              current-prefix-arg)))
  (let* ((data (km-pass-read-entry-data entry))
         (field (km-pass--field data km-pass-user-fields)))
    (km-pass--copy-sensitive (cdr field)
                             (format "%s for %s"
                                     (or (car field) "username") entry))))

;;;###autoload
(defun km-pass-copy-entry-field (entry &optional field)
  "Copy FIELD from ENTRY and clear it automatically."
  (interactive
   (list (km-pass--read-entry "Copy field from: " t nil
                              current-prefix-arg)))
  (let* ((data (km-pass-read-entry-data entry))
         (fields (km-pass-entry-data-fields data))
         (field-name
          (or field
              (completing-read "Field: " (mapcar #'car fields) nil t)))
         (pair (seq-find (lambda (candidate)
                           (km-pass--string-equal-ignore-case
                            field-name (car candidate)))
                         fields)))
    (km-pass--copy-sensitive (cdr pair)
                             (format "%s for %s" field-name entry))))

(defalias 'km-pass-copy-field #'km-pass-copy-entry-field)

;;;###autoload
(defun km-pass-browse-url (entry)
  "Open the preferred URL from ENTRY."
  (interactive
   (list (km-pass--read-entry "Browse URL from: " t nil
                              current-prefix-arg)))
  (let* ((data (km-pass-read-entry-data entry))
         (field (km-pass--field data km-pass-url-fields)))
    (unless field
      (user-error "No URL field found in %s" entry))
    (browse-url (cdr field))))

;;; Entry creation and management

(defvar-local km-pass-edit-new-entry-p nil)

(defvar km-pass-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'km-pass-edit-save)
    (define-key map (kbd "C-c C-k") #'km-pass-edit-cancel)
    map)
  "Keymap for `km-pass-edit-mode'.")

(define-derived-mode km-pass-edit-mode text-mode "km-pass Edit"
  "Major mode for editing a password-store entry in memory.

Use \\[km-pass-edit-save] to send the contents to pass and
\\[km-pass-edit-cancel] to discard them."
  (setq-local backup-inhibited t)
  (setq-local auto-save-default nil)
  (setq-local create-lockfiles nil)
  (setq-local buffer-offer-save nil)
  (setq-local save-place-mode nil)
  (auto-save-mode -1)
  (setq-local header-line-format '(:eval (km-pass--entry-header-line))))

(defun km-pass--edit-buffer-name (entry)
  "Return a secure editing buffer name for ENTRY."
  (format "*km-pass edit: %s*" entry))

;;;###autoload
(defun km-pass-edit (entry)
  "Edit existing password-store ENTRY in a non-file buffer."
  (interactive
   (list (km-pass--read-entry "Edit entry: " t nil current-prefix-arg)))
  (let ((plaintext (km-pass--show-entry entry))
        (buffer (get-buffer-create (km-pass--edit-buffer-name entry))))
    (pop-to-buffer buffer)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert plaintext)
      (unless (bolp)
        (insert "\n")))
    (km-pass-edit-mode)
    (setq-local km-pass-current-entry entry
                km-pass-edit-new-entry-p nil)
    (set-buffer-modified-p nil)
    (goto-char (point-min))))

(defun km-pass--get-region ()
  "Return trimmed active region text, unless empty."
  (when (use-region-p)
    (let ((str (string-trim (buffer-substring-no-properties (region-beginning)
                                                            (region-end)))))
      (unless (string-empty-p str)
        str))))

;;;###autoload
(defun km-pass-new (entry)
  "Create a new password-store ENTRY in a secure edit buffer."
  (interactive
   (list
    (completing-read "New entry: " (km-pass-list-entries)
                     nil nil (km-pass--get-region) 'km-pass-entry-history)))
  (when (string-empty-p entry)
    (user-error "Entry name cannot be empty"))
  (when (km-pass-entry-exists-p entry)
    (user-error "Entry already exists: %s" entry))
  (let ((buffer (get-buffer-create (km-pass--edit-buffer-name entry))))
    (pop-to-buffer buffer)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert km-pass-entry-template))
    (km-pass-edit-mode)
    (setq-local km-pass-current-entry entry
                km-pass-edit-new-entry-p t)
    (set-buffer-modified-p t)
    (goto-char (point-min))
    (message
     (substitute-command-keys
      "Enter the password on the first line; \\[km-pass-edit-save] saves"))))

(defun km-pass-edit-save ()
  "Save the current `km-pass-edit-mode' buffer through pass."
  (interactive)
  (unless (derived-mode-p 'km-pass-edit-mode)
    (user-error "Not editing a km-pass entry"))
  (let ((entry km-pass-current-entry)
        (contents (buffer-substring-no-properties (point-min) (point-max))))
    (when (string-empty-p (car (split-string contents "\n" nil)))
      (unless (yes-or-no-p "The password line is empty.  Save anyway? ")
        (user-error "Save cancelled")))
    (km-pass--pass (list "insert" "--multiline" "--force" entry)
                   contents
                   (format "Saving %s" entry))
    (km-pass--auth-source-forget-cache)
    (set-buffer-modified-p nil)
    (let ((buffer (current-buffer)))
      (km-pass-refresh-open-browsers entry)
      (kill-buffer buffer))
    (message "Saved %s" entry)))

(defun km-pass-edit-cancel ()
  "Discard the current `km-pass' editing buffer."
  (interactive)
  (when (or (not (buffer-modified-p))
            (yes-or-no-p (format "Discard changes to %s? "
                                 km-pass-current-entry)))
    (set-buffer-modified-p nil)
    (kill-buffer (current-buffer))))

;;;###autoload
(defun km-pass-generate (entry length &optional no-symbols)
  "Generate a password of LENGTH for ENTRY.

With optional NO-SYMBOLS, ask pass to avoid symbols."
  (interactive
   (list (km-pass--read-entry "Generate password for: " nil nil
                              current-prefix-arg)
         (read-number "Password length: " km-pass-password-length)
         (y-or-n-p "Exclude symbols? ")))
  (let ((exists (km-pass-entry-exists-p entry)))
    (when (and exists
               (not (yes-or-no-p (format "Replace password in %s? " entry))))
      (user-error "Generation cancelled"))
    (km-pass--pass
     (append (list "generate")
             ;; Preserve usernames, URLs, OTP URIs, and notes when replacing
             ;; the first line of an existing entry.
             (when exists (list "--in-place"))
             (when no-symbols (list "--no-symbols"))
             (list entry (number-to-string length)))
     nil (format "Generating password for %s" entry))
    (km-pass--auth-source-forget-cache)
    (km-pass-refresh-open-browsers entry)
    (message "Generated a %d-character password for %s" length entry)
    (when (yes-or-no-p "Edit fields for this entry now? ")
      (km-pass-edit entry))))

(defun km-pass-generate-action (key)
  "Compatibility wrapper that generates a password for KEY."
  (km-pass-generate
   (read-string "Generate password for: " key)
   km-pass-password-length))

;;;###autoload
(defun km-pass-rename (entry new-entry)
  "Rename or move password-store ENTRY to NEW-ENTRY."
  (interactive
   (let ((entry (km-pass--read-entry "Rename entry: " t nil
                                     current-prefix-arg)))
     (list entry
           (read-string (format "Rename %s to: " entry) entry))))
  (when (string-empty-p new-entry)
    (user-error "New entry name cannot be empty"))
  (when (equal entry new-entry)
    (user-error "The entry name did not change"))
  (when (and (km-pass-entry-exists-p new-entry)
             (not (yes-or-no-p (format "Replace existing %s? " new-entry))))
    (user-error "Rename cancelled"))
  (km-pass--pass (append (list "mv")
                         (when (km-pass-entry-exists-p new-entry)
                           (list "--force"))
                         (list entry new-entry))
                 nil (format "Renaming %s" entry))
  (km-pass--auth-source-forget-cache)
  (when (and (local-variable-p 'km-pass-current-entry)
             (equal km-pass-current-entry entry))
    (setq km-pass-current-entry new-entry)
    (cond
     ((derived-mode-p 'km-pass-view-mode)
      (rename-buffer (format "*km-pass: %s*" new-entry) t)
      (km-pass--render-entry-view))
     ((derived-mode-p 'km-pass-edit-mode)
      (rename-buffer (km-pass--edit-buffer-name new-entry) t))))
  (km-pass-refresh-open-browsers new-entry)
  (message "Renamed %s to %s" entry new-entry))

;;;###autoload
(defun km-pass-delete (entry)
  "Delete password-store ENTRY after confirmation."
  (interactive
   (list (km-pass--read-entry "Delete entry: " t nil current-prefix-arg)))
  (when (yes-or-no-p (format "Permanently delete %s? " entry))
    (km-pass--pass (list "rm" "--force" entry)
                   nil (format "Deleting %s" entry))
    (km-pass--auth-source-forget-cache)
    (km-pass-refresh-open-browsers)
    (message "Deleted %s" entry)))

;; Compatibility names from km-pass 0.1.
(defalias 'km-pass-delete-action #'km-pass-delete)
(defalias 'km-pass-rename-action #'km-pass-rename)

(defun km-pass-add-entry (&optional key)
  "Create an entry, initially suggesting KEY."
  (interactive)
  (km-pass-new
   (read-string "New entry: " key)))

;;; Entry viewing

(defvar-local km-pass-view-entry-data nil)
(defvar-local km-pass-view-secret-visible nil)
(defvar-local km-pass-view-secret-timer nil)

(defvar km-pass-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "p") #'km-pass-copy-password)
    (define-key map (kbd "u") #'km-pass-copy-username)
    (define-key map (kbd "f") #'km-pass-copy-entry-field)
    (define-key map (kbd "o") #'km-pass-copy-otp)
    (define-key map (kbd "b") #'km-pass-browse-url)
    (define-key map (kbd "v") #'km-pass-view-toggle-secret)
    (define-key map (kbd "e") #'km-pass-edit)
    (define-key map (kbd "a") #'km-pass-import-otp-screenshot)
    (define-key map (kbd ".") #'km-pass-entry-transient)
    (define-key map (kbd "g") #'km-pass-view-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `km-pass-view-mode'.")

(define-derived-mode km-pass-view-mode special-mode "km-pass View"
  "Major mode for safely viewing one password-store entry."
  (setq-local truncate-lines t)
  (setq-local header-line-format '(:eval (km-pass--entry-header-line))))

(defun km-pass--insert-view-line (label value &optional face)
  "Insert a view row containing LABEL and VALUE with optional FACE."
  (insert (propertize (format "%-12s" label) 'face 'font-lock-keyword-face))
  (insert (if face (propertize value 'face face) value) "\n"))

(defun km-pass--otp-uri-p (value)
  "Return non-nil when VALUE is an OTP authentication URI."
  (and (stringp value) (string-match-p "\\`otpauth://" value)))

(defun km-pass--render-entry-view ()
  "Render the current entry-view buffer."
  (let ((inhibit-read-only t)
        (data km-pass-view-entry-data)
        (entry km-pass-current-entry))
    (erase-buffer)
    (insert (propertize entry 'face 'km-pass-title-face) "\n\n")
    (km-pass--insert-view-line
     "Password"
     (if km-pass-view-secret-visible
         (km-pass-entry-data-secret data)
       (make-string 16 ?•))
     (when km-pass-view-secret-visible 'warning))
    (dolist (field (km-pass-entry-data-fields data))
      (unless (km-pass--otp-uri-p (cdr field))
        (km-pass--insert-view-line (concat (car field) ":")
                                   (cdr field))))
    (when (km-pass-entry-data-otp-uris data)
      (km-pass--insert-view-line "OTP" "configured" 'success))
    (insert "\n"
            (substitute-command-keys
             (concat "\\[km-pass-copy-password] password   "
                     "\\[km-pass-copy-username] username   "
                     "\\[km-pass-copy-entry-field] field   "
                     "\\[km-pass-copy-otp] OTP   "
                     "\\[km-pass-view-toggle-secret] reveal   "
                     "\\[km-pass-edit] edit   "
                     "\\[km-pass-entry-transient] actions")))
    (goto-char (point-min))))

;;;###autoload
(defun km-pass-view (entry)
  "Open a masked view of password-store ENTRY."
  (interactive
   (list (km-pass--read-entry "View entry: " t nil current-prefix-arg)))
  (let ((buffer (get-buffer-create (format "*km-pass: %s*" entry)))
        (data (km-pass-read-entry-data entry)))
    (pop-to-buffer buffer)
    (km-pass-view-mode)
    (setq-local km-pass-current-entry entry
                km-pass-view-entry-data data
                km-pass-view-secret-visible nil)
    (km-pass--render-entry-view)))

(defun km-pass-view-refresh ()
  "Refresh the current entry view from pass."
  (interactive)
  (unless km-pass-current-entry
    (user-error "No entry is associated with this buffer"))
  (setq km-pass-view-entry-data
        (km-pass-read-entry-data km-pass-current-entry)
        km-pass-view-secret-visible nil)
  (km-pass--render-entry-view)
  (message "Refreshed %s" km-pass-current-entry))

(defun km-pass-view-toggle-secret ()
  "Reveal the password temporarily, or mask it immediately."
  (interactive)
  (when (timerp km-pass-view-secret-timer)
    (cancel-timer km-pass-view-secret-timer))
  (setq km-pass-view-secret-visible (not km-pass-view-secret-visible))
  (km-pass--render-entry-view)
  (when km-pass-view-secret-visible
    (let ((buffer (current-buffer)))
      (setq km-pass-view-secret-timer
            (run-at-time
             10 nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq km-pass-view-secret-visible nil)
                   (km-pass--render-entry-view)))))))))

;;; Entry browser

(defvar-local km-pass-filter nil)

(defvar km-pass-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'km-pass-view)
    (define-key map (kbd "SPC") #'km-pass-entry-transient)
    (define-key map (kbd ".") #'km-pass-entry-transient)
    (define-key map (kbd "c") #'km-pass-copy-password)
    (define-key map (kbd "u") #'km-pass-copy-username)
    (define-key map (kbd "o") #'km-pass-copy-otp)
    (define-key map (kbd "f") #'km-pass-copy-entry-field)
    (define-key map (kbd "b") #'km-pass-browse-url)
    (define-key map (kbd "a") #'km-pass-import-otp-screenshot)
    (define-key map (kbd "n") #'km-pass-new)
    (define-key map (kbd "N") #'km-pass-generate)
    (define-key map (kbd "e") #'km-pass-edit)
    (define-key map (kbd "r") #'km-pass-rename)
    (define-key map (kbd "d") #'km-pass-delete)
    (define-key map (kbd "/") #'km-pass-filter)
    (define-key map (kbd "G") #'km-pass-refresh)
    (define-key map (kbd "?") #'km-pass-transient)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `km-pass-mode'.")

(define-derived-mode km-pass-mode tabulated-list-mode "km-pass"
  "Major mode for browsing password-store entries."
  (setq tabulated-list-format
        [("Entry" 34 t)
         ("Directory" 36 t)
         ("Modified" 19 t)])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Entry" . nil))
  (setq tabulated-list-entries #'km-pass--browser-entries)
  (add-hook 'tabulated-list-revert-hook #'km-pass-refresh nil t)
  (tabulated-list-init-header))

(defun km-pass--entry-modification-time (entry)
  "Return the modification time of encrypted ENTRY."
  (file-attribute-modification-time
   (file-attributes
    (expand-file-name (concat entry ".gpg") (km-pass--store-directory)))))

(defun km-pass--browser-entries ()
  "Return `tabulated-list-entries' for the `km-pass' browser."
  (let ((filter (and km-pass-filter (regexp-quote km-pass-filter))))
    (mapcar
     (lambda (entry)
       (let ((directory (or (file-name-directory entry) "")))
         (list entry
               (vector
                (file-name-nondirectory entry)
                (directory-file-name directory)
                (format-time-string
                 "%Y-%m-%d %H:%M"
                 (km-pass--entry-modification-time entry))))))
     (seq-filter
      (lambda (entry)
        (or (not filter)
            (string-match-p filter entry)))
      (km-pass-list-entries)))))

;;;###autoload
(defun km-pass ()
  "Open the password-store browser."
  (interactive)
  (let ((buffer (get-buffer-create "*km-pass*")))
    (pop-to-buffer buffer)
    (unless (derived-mode-p 'km-pass-mode)
      (km-pass-mode))
    (km-pass-refresh)))

(defun km-pass-refresh (&optional target)
  "Refresh the `km-pass' browser and optionally select TARGET."
  (interactive)
  (unless (derived-mode-p 'km-pass-mode)
    (user-error "Not in a km-pass browser"))
  (let ((entry (or target (tabulated-list-get-id))))
    (tabulated-list-print t)
    (when entry
      (km-pass--browser-goto-entry entry))))

(defun km-pass--browser-goto-entry (entry)
  "Move point to ENTRY in the current `km-pass' browser."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (not (eobp)))
      (when (equal (tabulated-list-get-id) entry)
        (setq found t))
      (unless found
        (forward-line 1)))
    found))

(defun km-pass-refresh-open-browsers (&optional target)
  "Refresh every open `km-pass' browser and optionally select TARGET."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'km-pass-mode)
        (km-pass-refresh target)))))

(defun km-pass-filter (filter)
  "Restrict the current browser to entries containing FILTER.

An empty string clears the filter."
  (interactive (list (read-string "Filter entries: " km-pass-filter)))
  (setq km-pass-filter (unless (string-empty-p filter) filter))
  (km-pass-refresh)
  (message "%s" (if km-pass-filter
                     (format "Showing entries matching %s" km-pass-filter)
                   "Entry filter cleared")))

;;; OTP metadata and operations

(defun km-pass--query-parameters (query)
  "Parse URL QUERY into an alist without exposing it to another process."
  (mapcar
   (lambda (part)
     (let* ((pieces (split-string part "="))
            (key (url-unhex-string (or (car pieces) "")))
            (value (url-unhex-string
                    (mapconcat #'identity (cdr pieces) "="))))
       (cons key value)))
   (split-string (or query "") "&" t)))

(defun km-pass--query-value (name parameters)
  "Return NAME from query PARAMETERS, comparing case-insensitively."
  (cdr
   (seq-find (lambda (parameter)
               (km-pass--string-equal-ignore-case name (car parameter)))
             parameters)))

(defun km-pass-parse-otp-uri (uri)
  "Parse non-secret metadata from an OTP authentication URI.

Return a plist.  The secret parameter is deliberately omitted."
  (setq uri (string-trim uri))
  (unless (string-match "\\`otpauth://\\([^/]+\\)/\\(.+\\)\\'" uri)
    (user-error "The QR code does not contain a valid otpauth URI"))
  (let* ((type (downcase (match-string 1 uri)))
         (payload (match-string 2 uri))
         (question (string-match "[?]" payload))
         (label (url-unhex-string
                 (if question (substring payload 0 question) payload)))
         (query (km-pass--query-parameters
                 (and question (substring payload (1+ question)))))
         (label-parts (split-string label ":[[:space:]]*"))
         (label-issuer (and (> (length label-parts) 1)
                            (car label-parts)))
         (account (if (> (length label-parts) 1)
                      (mapconcat #'identity (cdr label-parts) ":")
                    label)))
    (list :type type
          :label label
          :issuer (or (km-pass--query-value "issuer" query) label-issuer)
          :account account
          :algorithm (km-pass--query-value "algorithm" query)
          :digits (km-pass--query-value "digits" query)
          :period (km-pass--query-value "period" query)
          :counter (km-pass--query-value "counter" query))))

(defun km-pass--otp-description (metadata)
  "Return a safe one-line description of OTP METADATA."
  (string-join
   (delq nil
         (list (plist-get metadata :issuer)
               (plist-get metadata :account)
               (and (plist-get metadata :type)
                    (upcase (plist-get metadata :type)))))
   " — "))

(defun km-pass--confirm-otp-import (metadata entry method)
  "Ask to import OTP METADATA into ENTRY using METHOD."
  (yes-or-no-p
   (format "%s %s OTP%s%s %s? "
           (capitalize (symbol-name method))
           (upcase (or (plist-get metadata :type) "OTP"))
           (if-let* ((issuer (plist-get metadata :issuer)))
               (format " for %s" issuer)
             "")
           (if-let* ((account (plist-get metadata :account)))
               (format " (%s)" account)
             "")
           (if (eq method 'append)
               (format "to %s" entry)
             (format "as %s" entry)))))

(defun km-pass--import-otp-uri (uri entry)
  "Import OTP URI into ENTRY and return ENTRY."
  (let* ((metadata (km-pass-parse-otp-uri uri))
         (method (if (km-pass-entry-exists-p entry) 'append 'insert)))
    (unless (km-pass--confirm-otp-import metadata entry method)
      (user-error "OTP import cancelled"))
    (km-pass--pass
     (list "otp" (symbol-name method) "--force" entry)
     (concat (string-trim uri) "\n")
     (format "Importing OTP into %s" entry))
    (km-pass--auth-source-forget-cache)
    (km-pass-refresh-open-browsers entry)
    (message "Imported %s into %s"
             (km-pass--otp-description metadata) entry)
    entry))

;;;###autoload
(defun km-pass-import-otp-uri (entry uri)
  "Select password-store ENTRY first, then import OTP URI into it."
  (interactive
   (list (km-pass--read-entry "Destination entry: " nil nil
                              current-prefix-arg)
         (read-passwd "OTP URI: " t)))
  (km-pass--import-otp-uri uri entry))

(defun km-pass-append-otp (entry otp-uri)
  "Compatibility command that appends OTP-URI to ENTRY."
  (interactive
   (list (km-pass--read-entry "Destination entry: " nil nil
                              current-prefix-arg)
         (read-passwd "OTP URI: " t)))
  (km-pass--import-otp-uri otp-uri entry))

;;;###autoload
(defun km-pass-copy-otp (entry)
  "Copy the current one-time password for ENTRY."
  (interactive
   (list (km-pass--read-entry "Copy OTP from: " t nil
                              current-prefix-arg)))
  (km-pass--copy-sensitive
   (string-trim
    (km-pass--pass (list "otp" entry) nil
                   (format "Getting OTP for %s" entry)))
   (format "one-time code for %s" entry)))

;;;###autoload
(defun km-pass-show-otp-qr (entry)
  "Display the terminal QR code for the OTP configured in ENTRY."
  (interactive
   (list (km-pass--read-entry "Show OTP QR for: " t nil
                              current-prefix-arg)))
  (let ((output
         (km-pass--pass (list "otp" "uri" "--qrcode" entry)
                        nil (format "Reading OTP QR for %s" entry)))
        (buffer (get-buffer-create "*km-pass OTP QR*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert output)
        (special-mode)
        (setq-local km-pass-current-entry entry)
        (setq-local header-line-format
                    '(:eval (km-pass--entry-header-line)))))
    (pop-to-buffer buffer)))

;;; Screenshot discovery and live preview

(defun km-pass--macos-screenshot-directory ()
  "Return the configured macOS screenshot directory, if available."
  (when (eq system-type 'darwin)
    (condition-case nil
        (let* ((result
                (km-pass--call
                 "defaults"
                 '("read" "com.apple.screencapture" "location")))
               (directory (string-trim
                           (km-pass-process-result-stdout result))))
          (when (and (zerop (km-pass-process-result-status result))
                     (not (string-empty-p directory)))
            (expand-file-name directory)))
      (error nil))))

(declare-function xdg-user-dir "xdg" (name))

(defun km-pass--xdg-user-directory (name)
  "Return GNU/Linux XDG user directory NAME, if configured."
  (when (and (eq system-type 'gnu/linux)
             (require 'xdg nil t))
    (ignore-errors (xdg-user-dir name))))

(defun km-pass--default-screenshot-directories ()
  "Return platform-appropriate screenshot directory candidates."
  (pcase system-type
    ('darwin
     (list (km-pass--macos-screenshot-directory)
           "~/Desktop"))
    ('gnu/linux
     (let ((pictures (km-pass--xdg-user-directory "PICTURES"))
           (desktop (km-pass--xdg-user-directory "DESKTOP")))
       (list (and pictures (expand-file-name "Screenshots" pictures))
             pictures
             desktop
             "~/Pictures/Screenshots"
             "~/Pictures"
             "~/Desktop")))
    (_ '("~/Pictures/Screenshots" "~/Pictures" "~/Desktop"))))

(defun km-pass--screenshot-directories ()
  "Return existing directories searched for screenshots."
  (seq-filter
   #'file-directory-p
   (delete-dups
    (mapcar #'expand-file-name
            (or km-pass-screenshot-directories
                (delq nil (km-pass--default-screenshot-directories)))))))

(defun km-pass--image-file-p (file)
  "Return non-nil when FILE has a configured image extension."
  (let ((extension (file-name-extension file)))
    (and extension
         (member (downcase extension)
                 (mapcar #'downcase km-pass-screenshot-file-extensions)))))

(defun km-pass--recent-screenshot-p (file now)
  "Return non-nil when FILE is a recent supported image relative to NOW."
  (and (file-regular-p file)
       (file-readable-p file)
       (km-pass--image-file-p file)
       (or (not km-pass-screenshot-max-age)
           (<= (float-time
                (time-subtract
                 now
                 (file-attribute-modification-time (file-attributes file))))
               km-pass-screenshot-max-age))))

(defun km-pass-recent-screenshots ()
  "Return recent screenshot paths, newest first."
  (let ((now (current-time)) files)
    (dolist (directory (km-pass--screenshot-directories))
      (dolist (file (directory-files directory t directory-files-no-dot-files-regexp))
        (when (km-pass--recent-screenshot-p file now)
          (push file files))))
    (sort (delete-dups files)
          (lambda (left right)
            (time-less-p
             (file-attribute-modification-time (file-attributes right))
             (file-attribute-modification-time (file-attributes left)))))))

(defun km-pass--human-age (time)
  "Return a short human-readable age for TIME."
  (let ((seconds (max 0 (truncate (float-time (time-subtract
                                                (current-time) time))))))
    (cond
     ((< seconds 60) "now")
     ((< seconds 3600) (format "%dm ago" (/ seconds 60)))
     ((< seconds 86400) (format "%dh ago" (/ seconds 3600)))
     (t (format "%dd ago" (/ seconds 86400))))))

(defun km-pass--screenshot-annotation (candidate)
  "Return a completion annotation for screenshot CANDIDATE."
  (when (file-exists-p candidate)
    (let* ((attributes (file-attributes candidate))
           (time (file-attribute-modification-time attributes))
           (size (file-attribute-size attributes)))
      (format "  %-8s %7.1f KB"
              (km-pass--human-age time)
              (/ size 1024.0)))))

(defun km-pass--minibuffer-metadata ()
  "Return completion metadata for the active minibuffer."
  (completion-metadata (minibuffer-contents)
                       minibuffer-completion-table
                       minibuffer-completion-predicate))

(declare-function vertico--candidate "ext:vertico")
(declare-function vertico--update "ext:vertico")
(declare-function ivy-state-current "ext:ivy")
(declare-function ivy--expand-file-name "ext:ivy")

(defun km-pass--selected-completion-candidate ()
  "Return the candidate selected by the current completion UI."
  (cond
   ((and (bound-and-true-p vertico--input)
         (fboundp 'vertico--candidate)
         (fboundp 'vertico--update))
    (vertico--update)
    (vertico--candidate))
   ((and (boundp 'ivy-last)
         (boundp 'ivy-text)
         (fboundp 'ivy-state-current))
    (let ((candidate (ivy-state-current ivy-last)))
      (if (stringp candidate) candidate ivy-text)))
   ((minibufferp)
    (let ((contents (minibuffer-contents)))
      (if (test-completion contents
                           minibuffer-completion-table
                           minibuffer-completion-predicate)
          contents
        (car (completion-all-sorted-completions)))))))

(defun km-pass-preview-image (file)
  "Display image FILE in the `km-pass' preview side window."
  (interactive "fImage: ")
  (when (and file (file-readable-p file) (km-pass--image-file-p file))
    (let* ((buffer (get-buffer-create km-pass--preview-buffer-name))
           (window
            (display-buffer-in-side-window
             buffer '((side . right) (slot . 1) (window-width . 0.42)))))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (condition-case err
              (let* ((image (create-image file nil nil))
                     (size (image-size image t))
                     (edges (window-inside-pixel-edges window))
                     (maximum-width (max 1 (- (nth 2 edges) (nth 0 edges) 24)))
                     (maximum-height (max 1 (- (nth 3 edges) (nth 1 edges) 24)))
                     (scale (min 1.0
                                 (/ (float maximum-width) (car size))
                                 (/ (float maximum-height) (cdr size))))
                     (scaled-image
                      (if (< scale 1.0)
                          (create-image file nil nil
                                        :width (max 1
                                                    (floor (* scale
                                                              (car size)))))
                        image)))
                (insert-image scaled-image))
            (error
             (insert (format "Cannot preview %s\n\n%s"
                             file (error-message-string err)))))
          (setq-local header-line-format (abbreviate-file-name file))
          (special-mode))))))

(defun km-pass-preview-selected-screenshot ()
  "Preview the screenshot currently selected during completion."
  (interactive)
  (when-let* ((candidate (km-pass--selected-completion-candidate)))
    (km-pass-preview-image candidate)))

(defun km-pass--schedule-screenshot-preview ()
  "Schedule preview of the current screenshot completion candidate."
  (when (timerp km-pass--preview-timer)
    (cancel-timer km-pass--preview-timer))
  (let ((minibuffer (current-buffer)))
    (setq km-pass--preview-timer
          (run-with-idle-timer
           km-pass-preview-delay nil
           (lambda ()
             (when (buffer-live-p minibuffer)
               (with-current-buffer minibuffer
                 (when (minibufferp)
                   (km-pass-preview-selected-screenshot)))))))))

(defun km-pass--finish-screenshot-completion ()
  "Clean up screenshot completion preview state."
  (when (timerp km-pass--preview-timer)
    (cancel-timer km-pass--preview-timer))
  (setq km-pass--preview-timer nil)
  (when-let* ((buffer (get-buffer km-pass--preview-buffer-name)))
    (kill-buffer buffer)))

(defun km-pass--read-screenshot ()
  "Read a recent screenshot with live preview."
  (let ((screenshots (km-pass-recent-screenshots)))
    (unless screenshots
      (user-error
       "No recent images found; customize `km-pass-screenshot-directories'"))
    (let ((completion-extra-properties
           `(:annotation-function ,#'km-pass--screenshot-annotation
             :category km-pass-screenshot)))
      (minibuffer-with-setup-hook
          (lambda ()
            (define-key (current-local-map) (kbd "C-j")
                        #'km-pass-preview-selected-screenshot)
            (add-hook 'post-command-hook
                      #'km-pass--schedule-screenshot-preview nil t)
            (add-hook 'minibuffer-exit-hook
                      #'km-pass--finish-screenshot-completion nil t)
            (km-pass--schedule-screenshot-preview))
        (completing-read "OTP screenshot: " screenshots nil t nil
                         'km-pass-screenshot-history (car screenshots))))))

(defun km-pass-decode-otp-image (file)
  "Decode FILE and return one OTP URI.

If the image contains several OTP QR codes, ask which safe metadata label to
use; secret query parameters are never shown as completion candidates."
  (unless (and (file-regular-p file) (file-readable-p file))
    (user-error "Image is not a readable regular file: %s" file))
  (let* ((result (km-pass--call km-pass-zbarimg-program
                                (list "-q" "--raw" file)))
         (output (km-pass--ensure-success result "Decoding QR image"))
         (uris (delete-dups
                (seq-filter
                 (lambda (line) (string-match-p "\\`otpauth://" line))
                 (mapcar #'string-trim (split-string output "\n" t))))))
    (pcase uris
      ('() (user-error "No otpauth QR code was found in %s"
                       (file-name-nondirectory file)))
      (`(,uri) uri)
      (_
       (let ((candidates
              (cl-loop for uri in uris
                       for index from 1
                       for metadata = (km-pass-parse-otp-uri uri)
                       collect
                       (cons (format "%d. %s" index
                                     (km-pass--otp-description metadata))
                             uri))))
         (cdr (assoc (completing-read "Several OTP codes found: "
                                      candidates nil t)
                     candidates)))))))

(defun km-pass--cleanup-imported-screenshot (file)
  "Apply `km-pass-imported-screenshot-action' to FILE."
  (let ((action
         (if (eq km-pass-imported-screenshot-action 'ask)
             (caddr
              (read-multiple-choice
               (format "What should happen to %s? "
                       (file-name-nondirectory file))
               '((?k "keep it" keep)
                 (?t "move it to Trash" trash)
                 (?d "delete it permanently" delete))))
           km-pass-imported-screenshot-action)))
    (pcase action
      ('keep nil)
      ('trash
       (let ((delete-by-moving-to-trash t))
         (delete-file file))
       (message "Moved %s to Trash" (file-name-nondirectory file)))
      ('delete
       (when (or (not (eq km-pass-imported-screenshot-action 'ask))
                 (yes-or-no-p (format "Permanently delete %s? " file)))
         (delete-file file)
         (message "Deleted %s" file))))))

;;;###autoload
(defun km-pass-import-otp-screenshot (&optional entry image)
  "Import an OTP QR screenshot IMAGE into password-store ENTRY.

When called interactively, select ENTRY first and then select IMAGE with live
preview."
  (interactive
   (list (km-pass--read-entry "Destination entry: " nil nil
                              current-prefix-arg)
         (km-pass--read-screenshot)))
  (let* ((entry (or entry
                    (km-pass--read-entry "Destination entry: " nil)))
         (image (or image (km-pass--read-screenshot)))
         (uri (km-pass-decode-otp-image image)))
    (km-pass--import-otp-uri uri entry)
    (condition-case err
        (km-pass--cleanup-imported-screenshot image)
      (error
       (message "OTP was imported, but screenshot cleanup failed: %s"
                (error-message-string err))))
    (when (and km-pass-copy-otp-after-import
               (yes-or-no-p "Copy the current one-time code? "))
      (km-pass-copy-otp entry))
    entry))

(defun km-pass-append-otp-from-image (entry qr-image-filename)
  "Compatibility wrapper to import QR-IMAGE-FILENAME into ENTRY."
  (interactive
   (list (km-pass--read-entry "Destination entry: " nil nil
                              current-prefix-arg)
         (km-pass--read-screenshot)))
  (km-pass-import-otp-screenshot entry qr-image-filename))

(defun km-pass-has-secret-p (entry)
  "Return non-nil when ENTRY has a non-empty password."
  (let ((secret (km-pass-get-field entry 'secret t)))
    (and secret (not (string-empty-p secret)))))

(defun km-pass-has-username-p (entry)
  "Return non-nil when ENTRY has a preferred username field."
  (and (km-pass-get-field entry km-pass-user-fields t) t))

(defun km-pass-has-url-p (entry)
  "Return non-nil when ENTRY has a preferred URL field."
  (and (km-pass-get-field entry km-pass-url-fields t) t))

(defun km-pass-has-otp-auth-p (entry)
  "Return non-nil when ENTRY contains an OTP authentication URI."
  (condition-case nil
      (and (km-pass-entry-data-otp-uris (km-pass-read-entry-data entry)) t)
    (error nil)))

;;; Diagnostics

(defun km-pass--diagnostic-line (label value &optional face)
  "Return a fontified diagnostic line for LABEL and VALUE.

FACE is applied to VALUE and defaults to
`km-pass-diagnostic-value-face'."
  (concat "  "
          (propertize (concat label ":")
                      'face 'km-pass-diagnostic-label-face)
          " "
          (propertize (format "%s" value)
                      'face (or face 'km-pass-diagnostic-value-face))))

(defun km-pass--diagnostic-section (title)
  "Return a fontified diagnostic section TITLE."
  (propertize title 'face 'km-pass-section-face))

(defun km-pass--diagnostic-program (program args)
  "Return diagnostic lines for PROGRAM invoked with ARGS."
  (condition-case err
      (let* ((resolved (km-pass--resolve-program program))
             (result (km-pass--call resolved args))
             (version (car (split-string
                            (concat (km-pass-process-result-stdout result)
                                    (km-pass-process-result-stderr result))
                            "\n" t))))
        (list (km-pass--diagnostic-line
               "executable" resolved 'font-lock-constant-face)
              (if (zerop (km-pass-process-result-status result))
                  (km-pass--diagnostic-line "status" "available" 'success)
                (km-pass--diagnostic-line "status" "failed" 'error))
              (km-pass--diagnostic-line
               "version" (or version "unknown")
               (if version 'km-pass-diagnostic-value-face 'warning))))
    (error
     (list
      (km-pass--diagnostic-line
       "status"
       (format "unavailable (%s)" (error-message-string err))
       'error)))))

;;;###autoload
(defun km-pass-doctor ()
  "Display non-secret diagnostics for the `km-pass' environment."
  (interactive)
  (let ((buffer (get-buffer-create "*km-pass doctor*"))
        (store (km-pass--store-directory)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "km-pass diagnostics\n\n"
                            'face 'km-pass-title-face))
        (insert (km-pass--diagnostic-section "pass") "\n"
                (string-join
                 (km-pass--diagnostic-program km-pass-program '("--version"))
                 "\n")
                "\n\n")
        (insert (km-pass--diagnostic-section "zbarimg") "\n"
                (string-join
                 (km-pass--diagnostic-program
                  km-pass-zbarimg-program '("--version"))
                 "\n")
                "\n\n")
        (let ((readable (file-readable-p store)))
          (insert (km-pass--diagnostic-section "password store") "\n"
                  (km-pass--diagnostic-line
                   "directory" store 'font-lock-constant-face)
                  "\n"
                  (km-pass--diagnostic-line
                   "readable" (if readable "yes" "no")
                   (if readable 'success 'error))
                  "\n"
                  (km-pass--diagnostic-line
                   "entries" (length (km-pass-list-entries))
                   'font-lock-constant-face)
                  "\n\n"))
        (let ((directories (km-pass--screenshot-directories)))
          (insert (km-pass--diagnostic-section "screenshots") "\n"
                  (km-pass--diagnostic-line
                   "directories"
                   (if directories (string-join directories ", ") "none")
                   (if directories 'font-lock-constant-face 'warning))
                  "\n"
                  (km-pass--diagnostic-line
                   "recent images" (length (km-pass-recent-screenshots))
                   'font-lock-constant-face)
                  "\n\n"))
        (let ((png-support (image-type-available-p 'png)))
          (insert (km-pass--diagnostic-section "Emacs") "\n"
                  (km-pass--diagnostic-line "version" emacs-version)
                  "\n"
                  (km-pass--diagnostic-line "system" system-type)
                  "\n"
                  (km-pass--diagnostic-line
                   "PNG support" (if png-support "yes" "no")
                   (if png-support 'success 'warning))))
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buffer)))

;;; Transient interfaces

(defun km-pass-open-store-directory ()
  "Open the password-store directory in Dired."
  (interactive)
  (dired (km-pass--store-directory)))

(declare-function magit-status "ext:magit")

(defun km-pass-open-store-magit ()
  "Open the password-store repository in Magit."
  (interactive)
  (unless (require 'magit nil t)
    (user-error "Magit is not installed"))
  (magit-status (km-pass--store-directory)))

;;;###autoload (autoload 'km-pass-transient "km-pass" nil t)
(transient-define-prefix km-pass-transient ()
  "Global command interface for `km-pass'."
  ["Password store"
   ["Open"
    ("o" "Browser" km-pass)
    ("v" "View entry" km-pass-view)]
   ["Copy"
    ("w" "Password" km-pass-copy-password)
    ("u" "Username" km-pass-copy-username)
    ("f" "Another field" km-pass-copy-entry-field)
    ("t" "One-time code" km-pass-copy-otp)]
   ["Create and manage"
    ("n" "New entry" km-pass-new)
    ("g" "Generate password" km-pass-generate)
    ("e" "Edit entry" km-pass-edit)
    ("r" "Rename or move" km-pass-rename)
    ("d" "Delete entry" km-pass-delete)]
   ["OTP"
    ("a" "Import screenshot" km-pass-import-otp-screenshot)
    ("i" "Import URI" km-pass-import-otp-uri)
    ("q" "Show QR code" km-pass-show-otp-qr)]
   ["Tools"
    ("D" "Diagnose setup" km-pass-doctor)
    ("F" "Open store directory" km-pass-open-store-directory)
    ("M" "Open in Magit" km-pass-open-store-magit)]])

;;;###autoload (autoload 'km-pass-entry-transient "km-pass" nil t)
(transient-define-prefix km-pass-entry-transient ()
  "Contextual command interface for the current password entry."
  ["Current entry"
   ["Open and copy"
    ("RET" "View" km-pass-view)
    ("p" "Copy password" km-pass-copy-password)
    ("u" "Copy username" km-pass-copy-username)
    ("f" "Copy field" km-pass-copy-entry-field)
    ("b" "Browse URL" km-pass-browse-url)]
   ["OTP"
    ("o" "Copy one-time code" km-pass-copy-otp)
    ("a" "Import screenshot" km-pass-import-otp-screenshot)
    ("i" "Import URI" km-pass-import-otp-uri)
    ("q" "Show QR code" km-pass-show-otp-qr)]
   ["Manage"
    ("e" "Edit" km-pass-edit)
    ("g" "Generate password" km-pass-generate)
    ("r" "Rename or move" km-pass-rename)
    ("d" "Delete" km-pass-delete)]
   ["Navigation"
    ("j" "Next entry" next-line :transient t)
    ("k" "Previous entry" previous-line :transient t)
    ("G" "Refresh browser" km-pass-refresh :if-mode km-pass-mode)]])

;; Compatibility entry points from km-pass 0.1.
(defalias 'km-pass-mode-transient #'km-pass-entry-transient)

(defun km-pass-act (entry)
  "Open ENTRY and display its contextual action transient."
  (interactive
   (list (km-pass--read-entry "Act on entry: " t nil
                              current-prefix-arg)))
  (km-pass-view entry)
  (km-pass-entry-transient))

(provide 'km-pass)
;;; km-pass.el ends here
