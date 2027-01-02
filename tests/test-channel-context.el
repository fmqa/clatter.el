;;; test-channel-context.el --- Tests for IRCv3 channel-context routing -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for the IRCv3 channel-context client tag.  Tagged private
;; PRIVMSG/NOTICE/CTCP ACTION messages must be displayed in the tagged
;; channel instead of the sender's query buffer, and the sender nick
;; must be styled with the `clatter-routed-nick' face.

;;; Code:

(require 'test-helper)
(require 'clatter-ui)
(require 'clatter-notify)

(defmacro clatter-test-with-ctx-connection (conn &rest body)
  "Run BODY with a fresh mock CONN registered on \"testnet\".
Kills any buffers the test created and resets the buffer registry."
  (declare (indent 1))
  `(let ((initial-buffers clatter--buffer-alist)
         (,conn (clatter-test-make-connection)))
     (unwind-protect
         (progn ,@body)
       (dolist (entry clatter--buffer-alist)
         (when (and (not (memq entry initial-buffers))
                    (buffer-live-p (cdr entry)))
           (kill-buffer (cdr entry))))
       (setq clatter--buffer-alist initial-buffers)
       (clatter-test-cleanup))))

(defun clatter-test-ctx-hook-text (calls)
  "Return the text argument (4th) of the first captured hook CALLS."
  (nth 3 (car calls)))

(defun clatter-test-ctx-find-face (buf needle)
  "Return the face list at the first occurrence of NEEDLE in BUF."
  (with-current-buffer buf
    (save-excursion
      (goto-char (point-min))
      (when (search-forward needle nil t)
        (ensure-list (get-text-property (match-beginning 0) 'face))))))

(defun clatter-test-ctx-buffer-string (buf)
  "Return the plain contents of BUF."
  (with-current-buffer buf
    (buffer-substring-no-properties (point-min) (point-max))))

;; --- Tag extraction (handler layer) ---

(ert-deftest clatter-test-channel-context-privmsg-attaches-property ()
  "A +channel-context tag on a private PRIVMSG is stored on the text."
  (let (calls)
    (clatter-test-with-ctx-connection conn
      (setq calls (clatter-test-capture-hook
                   clatter-privmsg-hook
                   (clatter-dispatch-message
                    conn (clatter-test-parse
                          "@+channel-context=#chan :bot!~bot@host PRIVMSG testnick :I'm helping."))))
      (should (= (length calls) 1))
      (should (equal (nth 2 (car calls)) "testnick"))
      (should (equal (get-text-property 0 'clatter-channel-context
                                        (clatter-test-ctx-hook-text calls))
                     "#chan")))))

(ert-deftest clatter-test-channel-context-ignored-for-channel-messages ()
  "The tag is ignored when the message is already sent to a channel."
  (let (calls)
    (clatter-test-with-ctx-connection conn
      (setq calls (clatter-test-capture-hook
                   clatter-privmsg-hook
                   (clatter-dispatch-message
                    conn (clatter-test-parse
                          "@+channel-context=#chan :bot!~bot@host PRIVMSG #emacs :hello"))))
      (should (= (length calls) 1))
      (should-not (get-text-property 0 'clatter-channel-context
                                     (clatter-test-ctx-hook-text calls))))))

(ert-deftest clatter-test-channel-context-invalid-values-ignored ()
  "Tag values that are not valid channel names are ignored."
  (dolist (value (list "notachannel" "" "#" "#chan,x"
                       (concat "#" (make-string 50 ?a))))
    (let (calls)
      (clatter-test-with-ctx-connection conn
        (setq calls (clatter-test-capture-hook
                     clatter-privmsg-hook
                     (clatter-dispatch-message
                      conn (clatter-test-parse
                            (format "@+channel-context=%s :bot!~bot@host PRIVMSG testnick :hi"
                                    value)))))
        (should (= (length calls) 1))
        (should-not (get-text-property 0 'clatter-channel-context
                                       (clatter-test-ctx-hook-text calls)))))))

(ert-deftest clatter-test-channel-context-notice-attaches-property ()
  "A +channel-context tag on a private NOTICE is stored on the text."
  (let (calls)
    (clatter-test-with-ctx-connection conn
      (setq calls (clatter-test-capture-hook
                   clatter-notice-hook
                   (clatter-dispatch-message
                    conn (clatter-test-parse
                          "@+channel-context=#chan :bot!~bot@host NOTICE testnick :note"))))
      (should (= (length calls) 1))
      (should (equal (get-text-property 0 'clatter-channel-context
                                        (clatter-test-ctx-hook-text calls))
                     "#chan")))))

(ert-deftest clatter-test-channel-context-action-attaches-property ()
  "A +channel-context tag on a private CTCP ACTION is stored on the text."
  (let (calls)
    (clatter-test-with-ctx-connection conn
      (setq calls (clatter-test-capture-hook
                   clatter-action-hook
                   (clatter-dispatch-message
                    conn (clatter-test-parse
                          "@+channel-context=#chan :bot!~bot@host PRIVMSG testnick :\C-aACTION waves\C-a"))))
      (should (= (length calls) 1))
      (should (string= (clatter-test-ctx-hook-text calls) "waves"))
      (should (equal (get-text-property 0 'clatter-channel-context
                                        (clatter-test-ctx-hook-text calls))
                     "#chan")))))

;; --- UI routing and nick styling ---

(ert-deftest clatter-test-channel-context-routes-privmsg-to-channel ()
  "A tagged private PRIVMSG renders in the channel, not a query buffer."
  (clatter-test-with-ctx-connection conn
    (clatter-ui--on-privmsg conn '("bot" "user" "host") "testnick"
                            (propertize "hello from bot" 'clatter-channel-context "#chan")
                            nil)
    (let ((chan-buf (clatter-get-buffer "testnet" "#chan"))
          (query-buf (clatter-get-buffer "testnet" "bot")))
      (should chan-buf)
      (should-not query-buf)
      (with-current-buffer chan-buf
        (save-excursion
          (goto-char (point-min))
          (search-forward "hello from bot" nil t)
          (should (equal (get-text-property (match-beginning 0) 'clatter-channel-context)
                         "#chan")))
        (should (memq 'clatter-routed-nick
                      (clatter-test-ctx-find-face chan-buf "<bot>")))))))

(ert-deftest clatter-test-channel-context-routed-dm-does-not-display-query ()
  "Routed messages skip received-query display; plain DMs still show."
  (let ((clatter-receive-query-display 'buffer))
    (clatter-test-with-ctx-connection conn
      (let ((displayed nil))
        (cl-letf (((symbol-function 'display-buffer)
                   (lambda (&rest _) (setq displayed t))))
          (clatter-ui--on-privmsg conn '("bot" "user" "host") "testnick"
                                  (propertize "routed" 'clatter-channel-context "#chan")
                                  nil)
          (should-not displayed)
          (clatter-ui--on-privmsg conn '("alice" "user" "host") "testnick" "plain" nil)
          (should displayed))
        (should (clatter-get-buffer "testnet" "#chan"))
        (should (clatter-get-buffer "testnet" "alice"))
        (should-not (clatter-get-buffer "testnet" "bot"))))))

(ert-deftest clatter-test-channel-context-routes-notice-to-channel ()
  "A tagged private NOTICE renders in the channel, not a query buffer."
  (clatter-test-with-ctx-connection conn
    (clatter-ui--on-notice conn '("bot" "user" "host") "testnick"
                           (propertize "note body" 'clatter-channel-context "#chan")
                           nil)
    (let ((chan-buf (clatter-get-buffer "testnet" "#chan"))
          (query-buf (clatter-get-buffer "testnet" "bot")))
      (should chan-buf)
      (should-not query-buf)
      (should (string-match-p "note body"
                              (clatter-test-ctx-buffer-string chan-buf)))
      (should (memq 'clatter-routed-nick
                    (clatter-test-ctx-find-face chan-buf "-bot-"))))))

(ert-deftest clatter-test-channel-context-server-notice-routes-to-channel ()
  "A tagged NOTICE from a bare server name also routes to the channel."
  (clatter-test-with-ctx-connection conn
    (clatter-dispatch-message
     conn (clatter-test-parse
           "@+channel-context=#chan :server NOTICE testnick :service note"))
    (let ((chan-buf (clatter-get-buffer "testnet" "#chan"))
          (query-buf (clatter-get-buffer "testnet" "testnick")))
      (should chan-buf)
      (should-not query-buf)
      (should (string-match-p "service note"
                              (clatter-test-ctx-buffer-string chan-buf))))))

(ert-deftest clatter-test-channel-context-action-pipeline-routes-to-channel ()
  "A tagged CTCP ACTION dispatched end-to-end lands in the channel buffer."
  (clatter-test-with-ctx-connection conn
    (clatter-dispatch-message
     conn (clatter-test-parse
           "@+channel-context=#chan :bot!~bot@host PRIVMSG testnick :\C-aACTION waves\C-a"))
    (let ((chan-buf (clatter-get-buffer "testnet" "#chan"))
          (query-buf (clatter-get-buffer "testnet" "bot")))
      (should chan-buf)
      (should-not query-buf)
      (should (string-match-p "bot waves"
                              (clatter-test-ctx-buffer-string chan-buf)))
      (should (memq 'clatter-routed-nick
                    (clatter-test-ctx-find-face chan-buf "bot waves"))))))

;; --- Nick face ---

(ert-deftest clatter-test-channel-context-routed-nick-face-default ()
  "`clatter-routed-nick' is a user-configurable face, italic by default."
  (should (eq (face-attribute 'clatter-routed-nick :slant) 'italic))
  (unwind-protect
      (progn
        (face-spec-set 'clatter-routed-nick '((t :slant normal :weight bold)))
        (should (eq (face-attribute 'clatter-routed-nick :weight) 'bold)))
    (face-spec-set 'clatter-routed-nick '((t :slant italic)))))

;; --- Notifications ---

(ert-deftest clatter-test-channel-context-notify-targets-channel-buffer ()
  "Notifications for routed private messages point at the channel buffer."
  (let ((clatter-notify-cooldown 0)
        (clatter-notify--last-times (make-hash-table :test 'equal))
        captured)
    (clatter-test-with-ctx-connection conn
      (let ((chan-buf (clatter-get-or-create-buffer "testnet" "#chan"))
            (q-buf (clatter-get-or-create-buffer "testnet" "alice")))
        (cl-letf (((symbol-function 'clatter-notify--should-notify-p)
                   (lambda (&rest _) 'dm))
                  ((symbol-function 'clatter-notify--send)
                   (lambda (title body &optional buf)
                     (setq captured buf)
                     t)))
          (clatter-notify--on-privmsg conn '("bot" "user" "host") "testnick"
                                      (propertize "routed" 'clatter-channel-context "#chan")
                                      nil)
          (should (eq captured chan-buf))
          (clatter-notify--on-privmsg conn '("alice" "user" "host") "testnick" "plain" nil)
          (should (eq captured q-buf)))))))

;;; test-channel-context.el ends here
