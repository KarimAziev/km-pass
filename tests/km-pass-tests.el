;;; km-pass-tests.el --- Tests for km-pass -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'km-pass)

(ert-deftest km-pass-auth-source-enable-uses-km-pass-store ()
  (require 'auth-source-pass)
  (let ((auth-sources '("~/.authinfo"))
        (auth-source-pass-filename "/somewhere/else")
        (km-pass-store-directory "/tmp/km-pass-auth-source-store")
        cache-forgotten)
    (cl-letf (((symbol-function 'auth-source-forget-all-cached)
               (lambda () (setq cache-forgotten t))))
      (km-pass-auth-source-enable)
      (should (memq 'password-store auth-sources))
      (should (equal auth-source-pass-filename
                     "/tmp/km-pass-auth-source-store/"))
      (should (km-pass-auth-source-enabled-p))
      (should cache-forgotten))))

(ert-deftest km-pass-auth-source-cache-is-forgotten-only-for-shared-store ()
  (require 'auth-source-pass)
  (let ((auth-sources '(password-store))
        (auth-source-pass-filename "/tmp/km-pass-shared-store")
        (km-pass-store-directory "/tmp/km-pass-shared-store")
        (forgotten 0))
    (cl-letf (((symbol-function 'auth-source-forget-all-cached)
               (lambda () (cl-incf forgotten))))
      (km-pass--auth-source-forget-cache)
      (should (= forgotten 1))
      (setq auth-source-pass-filename "/tmp/a-different-store")
      (km-pass--auth-source-forget-cache)
      (should (= forgotten 1)))))

(ert-deftest km-pass-parse-entry-preserves-fields-and-otp ()
  (let* ((text (concat "correct horse battery staple\n"
                       "user: person@example.com\n"
                       "URL: https://example.com\n"
                       "recovery: first\n"
                       "recovery: second\n"
                       "otpauth://totp/Example:person?secret=REDACTED\n"
                       "a free-form note\n"))
         (data (km-pass-parse-entry text)))
    (should (equal (km-pass-entry-data-secret data)
                   "correct horse battery staple"))
    (should (equal (km-pass-entry-data-fields data)
                   '(("user" . "person@example.com")
                     ("URL" . "https://example.com")
                     ("recovery" . "first")
                     ("recovery" . "second"))))
    (should (= (length (km-pass-entry-data-otp-uris data)) 1))
    (should (member "a free-form note" (km-pass-entry-data-lines data)))))

(ert-deftest km-pass-field-selection-is-case-insensitive-and-prioritized ()
  (let ((data
         (km-pass-parse-entry
          "secret\nEmail: email@example.com\nLOGIN: preferred-user\n")))
    (should (equal (cdr (km-pass--field data '("login" "email")))
                   "preferred-user"))
    (should (equal (cdr (km-pass--field data '("email" "login")))
                   "email@example.com"))))

(ert-deftest km-pass-parse-otp-uri-omits-secret ()
  (let ((metadata
         (km-pass-parse-otp-uri
          (concat "otpauth://totp/GitHub:user%40example.com"
                  "?secret=TOPSECRET&issuer=GitHub&digits=6&period=30"))))
    (should (equal (plist-get metadata :type) "totp"))
    (should (equal (plist-get metadata :issuer) "GitHub"))
    (should (equal (plist-get metadata :account) "user@example.com"))
    (should (equal (plist-get metadata :digits) "6"))
    (should-not (memq :secret metadata))))

(ert-deftest km-pass-list-entries-does-not-decrypt ()
  (let ((directory (make-temp-file "km-pass-test-store-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "work" directory))
          (let ((file-name-handler-alist nil))
            (write-region "ciphertext" nil
                          (expand-file-name "personal.gpg" directory)
                          nil 'silent)
            (write-region "ciphertext" nil
                          (expand-file-name "work/github.gpg" directory)
                          nil 'silent))
          (let ((km-pass-store-directory directory))
            (should (equal (km-pass-list-entries)
                           '("personal" "work/github")))))
      (delete-directory directory t))))

(ert-deftest km-pass-browser-renders-encrypted-entry-index ()
  (let ((directory (make-temp-file "km-pass-browser-store-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "work" directory))
          (let ((file-name-handler-alist nil))
            (write-region "ciphertext" nil
                          (expand-file-name "work/github.gpg" directory)
                          nil 'silent))
          (let ((km-pass-store-directory directory))
            (with-temp-buffer
              (km-pass-mode)
              (km-pass-refresh)
              (should (equal (tabulated-list-get-id) "work/github"))
              (should (string-match-p "github" (buffer-string))))))
      (delete-directory directory t))))

(ert-deftest km-pass-entry-context-never-leaks-into-ordinary-buffers ()
  (let ((original-default (default-value 'km-pass-current-entry))
        prompted)
    (unwind-protect
        (progn
          ;; Even an accidentally changed default must not become context.
          (set-default 'km-pass-current-entry "account.samsung.com")
          (with-temp-buffer
            (emacs-lisp-mode)
            (cl-letf (((symbol-function 'km-pass-list-entries)
                       (lambda () '("chosen-entry")))
                      ((symbol-function 'completing-read)
                       (lambda (&rest _)
                         (setq prompted t)
                         "chosen-entry")))
              (should-not (km-pass--context-entry))
              (should (equal (km-pass--read-entry "Entry: " t)
                             "chosen-entry"))
              (should prompted))))
      (set-default 'km-pass-current-entry original-default))))


(ert-deftest km-pass-dedicated-buffer-context-is-local-and-prefix-overrides-it ()
  (with-temp-buffer
    (km-pass-view-mode)
    (setq-local km-pass-current-entry "context-entry")
    (should (equal (km-pass--read-entry "Entry: " t) "context-entry"))
    (cl-letf (((symbol-function 'km-pass-list-entries)
               (lambda () '("context-entry" "prompted-entry")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "prompted-entry")))
      (let ((current-prefix-arg '(4)))
        (should (equal (km-pass--read-entry "Entry: " t)
                       "prompted-entry"))))))

(ert-deftest km-pass-entry-header-identifies-dedicated-buffer ()
  (with-temp-buffer
    (km-pass-view-mode)
    (setq-local km-pass-current-entry "work/example")
    (should (string-match-p "work/example"
                            (substring-no-properties
                             (km-pass--entry-header-line))))))

(ert-deftest km-pass-entry-header-follows-local-key-customizations ()
  (with-temp-buffer
    (km-pass-edit-mode)
    (let ((map (copy-keymap (current-local-map))))
      (define-key map (kbd "C-c C-c") nil)
      (define-key map (kbd "C-c s") #'km-pass-edit-save)
      (use-local-map map)
      (let ((header (km-pass--entry-header-line)))
        (should (string-match-p "C-c s saves"
                                (substring-no-properties header)))
        (should (eq (get-text-property
                     (string-match "C-c s" header) 'face header)
                    'help-key-binding))))))

(ert-deftest km-pass-view-hints-follow-local-key-customizations ()
  (with-temp-buffer
    (km-pass-view-mode)
    (let ((map (copy-keymap (current-local-map))))
      (define-key map (kbd "p") nil)
      (define-key map (kbd "P") #'km-pass-copy-password)
      (use-local-map map)
      (setq-local km-pass-current-entry "work/example"
                  km-pass-view-entry-data (km-pass-parse-entry "secret\n"))
      (km-pass--render-entry-view)
      (should (string-match-p "P password" (buffer-string))))))

(ert-deftest km-pass-uri-import-prompts-for-entry-before-uri ()
  (let (events imported)
    (cl-letf (((symbol-function 'km-pass--read-entry)
               (lambda (&rest _)
                 (push 'entry events)
                 "work/example"))
              ((symbol-function 'read-passwd)
               (lambda (&rest _)
                 (push 'uri events)
                 "otpauth://totp/Example:user?secret=REDACTED"))
              ((symbol-function 'km-pass--import-otp-uri)
               (lambda (uri entry)
                 (push 'import events)
                 (setq imported (list entry uri)))))
      (call-interactively #'km-pass-import-otp-uri)
      (should (equal (nreverse events) '(entry uri import)))
      (should (equal (car imported) "work/example")))))

(ert-deftest km-pass-screenshot-import-prompts-for-entry-before-image ()
  (let (events)
    (cl-letf (((symbol-function 'km-pass--read-entry)
               (lambda (&rest _)
                 (push 'entry events)
                 "work/example"))
              ((symbol-function 'km-pass--read-screenshot)
               (lambda ()
                 (push 'image events)
                 "/tmp/example.png"))
              ((symbol-function 'km-pass-decode-otp-image)
               (lambda (_)
                 (push 'decode events)
                 "otpauth://totp/Example:user?secret=REDACTED"))
              ((symbol-function 'km-pass--import-otp-uri)
               (lambda (&rest _)
                 (push 'import events)))
              ((symbol-function 'km-pass--cleanup-imported-screenshot)
               (lambda (&rest _) nil)))
      (call-interactively #'km-pass-import-otp-screenshot)
      (should (equal (nreverse events) '(entry image decode import))))))

(ert-deftest km-pass-process-layer-keeps-stdin-out-of-arguments ()
  (let ((result (km-pass--call "cat" nil "sensitive input\n")))
    (should (zerop (km-pass-process-result-status result)))
    (should (equal (km-pass-process-result-stdout result)
                   "sensitive input\n"))))

(ert-deftest km-pass-linux-program-candidates-cover-common-gui-path-gaps ()
  (let ((system-type 'gnu/linux))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
      (let ((candidates (km-pass--program-candidates "pass")))
        (should (member "/usr/bin/pass" candidates))
        (should (member "/usr/local/bin/pass" candidates))
        (should (member "/home/linuxbrew/.linuxbrew/bin/pass" candidates))))))

(ert-deftest km-pass-macos-program-candidates-preserve-homebrew-support ()
  (let ((system-type 'darwin))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
      (let ((candidates (km-pass--program-candidates "pass")))
        (should (member "/opt/homebrew/bin/pass" candidates))
        (should (member "/usr/local/bin/pass" candidates))))))

(ert-deftest km-pass-explicit-program-path-has-no-unrelated-fallbacks ()
  (let ((system-type 'gnu/linux))
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
      (should (equal (km-pass--program-candidates "/custom/bin/pass")
                     '("/custom/bin/pass"))))))

(ert-deftest km-pass-install-hints-only-cover-managed-programs ()
  (let ((system-type 'darwin)
        (km-pass-program "pass")
        (km-pass-zbarimg-program "zbarimg"))
    (should (string-match-p "brew install pass"
                            (km-pass--program-install-hint "pass")))
    (should (string-empty-p (km-pass--program-install-hint "defaults")))))

(ert-deftest km-pass-linux-screenshot-discovery-uses-xdg-pictures ()
  (let ((system-type 'gnu/linux)
        (km-pass-screenshot-directories nil))
    (cl-letf (((symbol-function 'km-pass--xdg-user-directory)
               (lambda (name)
                 (pcase name
                   ("PICTURES" "/home/test/Images")
                   ("DESKTOP" "/home/test/Desk"))))
              ((symbol-function 'file-directory-p)
               (lambda (directory)
                 (member directory '("/home/test/Images/Screenshots"
                                     "/home/test/Images"
                                     "/home/test/Desk")))))
      (should (equal (km-pass--screenshot-directories)
                     '("/home/test/Images/Screenshots"
                       "/home/test/Images"
                       "/home/test/Desk"))))))

(ert-deftest km-pass-process-errors-redact-otp-seeds ()
  (let* ((uri "otpauth://totp/Example:user?secret=TOPSECRET&issuer=Example")
         (result (km-pass-process-result-create
                  :status 1
                  :stdout ""
                  :stderr (format "Invalid URI: %s" uri)))
         (output (km-pass--result-output result)))
    (should-not (string-match-p "TOPSECRET" output))
    (should-not (string-match-p "otpauth://" output))
    (should (string-match-p "redacted" output))))

(ert-deftest km-pass-diagnostic-program-fontifies-semantic-values ()
  (cl-letf (((symbol-function 'km-pass--resolve-program)
             (lambda (_) "/usr/bin/pass"))
            ((symbol-function 'km-pass--call)
             (lambda (&rest _)
               (km-pass-process-result-create
                :status 0 :stdout "pass 1.7.4\n" :stderr ""))))
    (let ((lines (km-pass--diagnostic-program "pass" '("--version"))))
      (should (equal (mapcar #'substring-no-properties lines)
                     '("  executable: /usr/bin/pass"
                       "  status: available"
                       "  version: pass 1.7.4")))
      (should (eq (get-text-property
                   (string-match "executable:" (car lines)) 'face (car lines))
                  'km-pass-diagnostic-label-face))
      (should (eq (get-text-property
                   (string-match "available" (cadr lines)) 'face (cadr lines))
                  'success)))))

(ert-deftest km-pass-import-selects-append-for-existing-entry ()
  (let (pass-args pass-input)
    (cl-letf (((symbol-function 'km-pass-entry-exists-p) (lambda (_) t))
              ((symbol-function 'km-pass--confirm-otp-import)
               (lambda (&rest _) t))
              ((symbol-function 'km-pass--pass)
               (lambda (args &optional input _operation)
                 (setq pass-args args
                       pass-input input)
                 ""))
              ((symbol-function 'km-pass-refresh-open-browsers)
               (lambda (&optional _) nil)))
      (let ((inhibit-message t))
        (km-pass--import-otp-uri
         "otpauth://totp/Example:user?secret=REDACTED&issuer=Example"
         "example/user"))
      (should (equal pass-args
                     '("otp" "append" "--force" "example/user")))
      (should (equal pass-input
                     (concat
                      "otpauth://totp/Example:user?secret=REDACTED"
                      "&issuer=Example\n"))))))

(ert-deftest km-pass-import-selects-insert-for-new-entry ()
  (let (pass-args)
    (cl-letf (((symbol-function 'km-pass-entry-exists-p) (lambda (_) nil))
              ((symbol-function 'km-pass--confirm-otp-import)
               (lambda (&rest _) t))
              ((symbol-function 'km-pass--pass)
               (lambda (args &rest _)
                 (setq pass-args args)
                 ""))
              ((symbol-function 'km-pass-refresh-open-browsers)
               (lambda (&optional _) nil)))
      (let ((inhibit-message t))
        (km-pass--import-otp-uri
         "otpauth://totp/Example:user?secret=REDACTED"
         "example/user"))
      (should (equal pass-args
                     '("otp" "insert" "--force" "example/user"))))))

(ert-deftest km-pass-generation-preserves-existing-entry-fields ()
  (let (pass-args cache-forgotten
        (answers '(t nil)))
    (cl-letf (((symbol-function 'km-pass-entry-exists-p) (lambda (_) t))
              ((symbol-function 'yes-or-no-p)
               (lambda (&rest _) (pop answers)))
              ((symbol-function 'km-pass--pass)
               (lambda (args &rest _)
                 (setq pass-args args)
                 ""))
              ((symbol-function 'km-pass-refresh-open-browsers)
               (lambda (&optional _) nil))
              ((symbol-function 'km-pass--auth-source-forget-cache)
               (lambda () (setq cache-forgotten t))))
      (let ((inhibit-message t))
        (km-pass-generate "example/user" 32))
      (should (equal pass-args
                     '("generate" "--in-place" "example/user" "32")))
      (should cache-forgotten))))

(ert-deftest km-pass-decode-image-rejects-non-otp-qr ()
  (let ((image (make-temp-file "km-pass-image-" nil ".png")))
    (unwind-protect
        (cl-letf (((symbol-function 'km-pass--call)
                   (lambda (&rest _)
                     (km-pass-process-result-create
                      :status 0 :stdout "https://example.com\n" :stderr ""))))
          (should-error (km-pass-decode-otp-image image) :type 'user-error))
      (delete-file image))))

(ert-deftest km-pass-sensitive-copy-clears-only-tracked-cell ()
  (let* ((kill-ring (list "unrelated value"))
         (kill-ring-yank-pointer kill-ring)
         (km-pass-clipboard-timeout nil)
         (km-pass--clipboard-cell nil)
         (km-pass--clipboard-value nil)
         (km-pass--clipboard-timer nil))
    (let ((inhibit-message t))
      (km-pass--copy-sensitive "secret" "test value"))
    (should (equal (car kill-ring) "secret"))
    (km-pass-clear-clipboard)
    (should-not (member "secret" kill-ring))
    (should (member "unrelated value" kill-ring))
    (should (equal (car kill-ring-yank-pointer) ""))
    (should-not km-pass--clipboard-cell)
    (should-not km-pass--clipboard-value)))

(ert-deftest km-pass-sensitive-clear-preserves-newer-clipboard-value ()
  (let* ((kill-ring (list "unrelated value"))
         (kill-ring-yank-pointer kill-ring)
         (km-pass-clipboard-timeout nil)
         (km-pass--clipboard-cell nil)
         (km-pass--clipboard-value nil)
         (km-pass--clipboard-timer nil))
    (let ((inhibit-message t))
      (km-pass--copy-sensitive "secret" "test value"))
    ;; Simulate another command copying a value before the timer fires.  Keep
    ;; the tracked cons cell in the ring so this also verifies identity-based
    ;; clearing rather than clearing whichever value is currently newest.
    (push "newer value" kill-ring)
    (setq kill-ring-yank-pointer kill-ring)
    (km-pass-clear-clipboard)
    (should (equal (car kill-ring-yank-pointer) "newer value"))
    (should-not (member "secret" kill-ring))
    (should (member "unrelated value" kill-ring))
    (should-not km-pass--clipboard-cell)
    (should-not km-pass--clipboard-value)))

(ert-deftest km-pass-screenshot-cleanup-honors-keep-choice ()
  (let ((km-pass-imported-screenshot-action 'ask)
        deleted)
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (&rest _) '(?k "keep it" keep)))
              ((symbol-function 'delete-file)
               (lambda (&rest _) (setq deleted t))))
      (km-pass--cleanup-imported-screenshot "/tmp/example.png")
      (should-not deleted))))

(provide 'km-pass-tests)
;;; km-pass-tests.el ends here
