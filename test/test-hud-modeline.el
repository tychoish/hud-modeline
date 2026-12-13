;;; test-hud-modeline.el --- ERT tests for hud-modeline.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests for hud-modeline segment rendering, lighter configuration, alignment,
;; and the segment management API.
;;
;; Run in a live session:  M-x ert RET "hud-modeline--" RET
;; Run in batch:
;;   emacs -batch -l test/test-helper.el -l lisp/hud-modeline.el \
;;         -l test/test-hud-modeline.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hud-modeline)

(defvar overmark-mode-hook nil)

(defvar anzu-cons-mode-line-p)
(defvar projectile-mode nil)
(defvar hud-modeline--test-inhibit nil
  "Dynamically bound sentinel for mode-line conditional tests.")
(defvar hud-modeline--test-global-sym nil
  "Dynamically bound sentinel for global-mode-string tests.")

(ert-deftest hud-modeline--format-mode-line-cond-nil-returns-empty ()
  "format-mode-line (COND THEN): returns empty string when COND is nil."
  (let ((hud-modeline--test-inhibit nil))
    (should (equal "" (format-mode-line '(hud-modeline--test-inhibit "shown"))))))

(ert-deftest hud-modeline--format-mode-line-3-element-else-dropped ()
  "format-mode-line (COND THEN ELSE): ELSE is silently dropped when COND is nil.
3-element mode-name format: (INHIBIT-VAR ORIGINAL LIGHTER).
With INHIBIT-VAR nil the C renderer shows LIGHTER, but format-mode-line
returns empty string instead in batch mode."
  (skip-unless noninteractive)
  (let ((hud-modeline--test-inhibit nil))
    (should (equal "" (format-mode-line '(hud-modeline--test-inhibit "original" "lighter"))))))

(ert-deftest hud-modeline--3-element-form-via-format-mode-line-returns-empty ()
  "format-mode-line of a 3-element mode-name returns empty string in batch mode.
Confirms format-mode-line does not evaluate the ELSE branch when the condition is nil."
  (skip-unless noninteractive)
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline-inhibit-major-mode "Fundamental" "fun"))
    (should (equal "" (format-mode-line mode-name nil nil (current-buffer))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--major-mode

(ert-deftest hud-modeline--major-mode-plain-string ()
  "`hud-modeline--major-mode' returns a plain mode-name string unchanged."
  (with-temp-buffer
    (setq-local mode-name "MyMode")
    (should (equal "MyMode" (hud-modeline--major-mode)))))

(ert-deftest hud-modeline--major-mode-truncates-long-name ()
  "`hud-modeline--major-mode' truncates names longer than `hud-modeline-mode-max-length'."
  (with-temp-buffer
    (setq-local mode-name "VeryLongModeName")
    (let ((hud-modeline-mode-max-length 8))
      (let ((result (hud-modeline--major-mode)))
        (should (equal 8 (length result)))
        (should (string-suffix-p "…" result))))))

(ert-deftest hud-modeline--major-mode-3-element-form-returns-lighter ()
  "`hud-modeline--major-mode' returns LIGHTER from a 3-element form."
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline-inhibit-major-mode "Fundamental" "fun"))
    (should (equal "fun" (hud-modeline--major-mode)))))

(ert-deftest hud-modeline--major-mode-inhibited-returns-original ()
  "When the inhibit variable is non-nil, the original name is shown."
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline--test-inhibit "Original" "lighter"))
    (let ((hud-modeline--test-inhibit t))
      (should (equal "Original" (hud-modeline--major-mode))))))

(ert-deftest hud-modeline--major-mode-uninhibited-returns-lighter ()
  "When the inhibit variable is nil, the lighter is shown."
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline--test-inhibit "Original" "lighter"))
    (let ((hud-modeline--test-inhibit nil))
      (should (equal "lighter" (hud-modeline--major-mode))))))

(ert-deftest hud-modeline--major-mode-name-captured-before-inhibit-binds ()
  "Mode name is captured correctly before the inhibit variable is bound.
This documents and tests the call-site ordering: hud-modeline--mode-segment
calls hud-modeline--major-mode first, then passes the result into
format-mode-line.  Once captured, the string is unaffected by subsequent
inhibit bindings."
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline--test-inhibit "Original" "lighter"))
    (let ((hud-modeline--test-inhibit nil))
      (let ((captured (hud-modeline--major-mode)))
        (let ((hud-modeline--test-inhibit t))
          (should (equal "lighter" captured)))))))

(ert-deftest hud-modeline--major-mode-symbol-void-returns-lighter ()
  "`hud-modeline--major-mode' returns lighter when the condition variable is void."
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline--test-void-var "Fundamental" "fun"))
    (makunbound 'hud-modeline--test-void-var)
    (should (equal "fun" (hud-modeline--major-mode)))))

(ert-deftest hud-modeline--major-mode-non-string-lighter-passthrough ()
  "hud-modeline--major-mode passes non-string lighters through unchanged."
  (with-temp-buffer
    (setq-local mode-name '(hud-modeline-inhibit-major-mode "Emacs-Lisp"
                                                            ("el" (lexical-binding ":l" ":d"))))
    (should (equal '("el" (lexical-binding ":l" ":d"))
                   (hud-modeline--major-mode)))))

(ert-deftest hud-modeline--major-mode-function-lighter ()
  "`hud-modeline--major-mode' evaluates a function lighter in `hud-modeline-lighter-specs'."
  (let ((hud-modeline-mode t)
        (hud-modeline-lighter-specs
         `((emacs-lisp-mode ,(lambda () "custom-fn") :major))))
    (with-temp-buffer
      (setq-local major-mode 'emacs-lisp-mode)
      (setq-local mode-name "Emacs-Lisp")
      (should (equal "custom-fn" (hud-modeline--major-mode))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--render-segments
;;
;; Alist values are now hud-modeline-segment structs.  Non-struct values
;; are filtered out by `hud-modeline-segment-p'; structs with enabled=nil
;; are filtered before the fn is called.

(ert-deftest hud-modeline--render-segments-concatenates-results ()
  "render-segments joins results of all enabled segment functions with a space."
  (let ((segs (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo))
                    (cons 'b (hud-modeline--make-segment :fn #'hud-modeline--test-seg-bar)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "foo"))
              ((symbol-function 'hud-modeline--test-seg-bar) (lambda () "bar")))
      (should (equal "foo bar" (hud-modeline--render-segments segs))))))

(ert-deftest hud-modeline--render-segments-skips-disabled ()
  "render-segments skips segments with enabled=nil."
  (let ((segs (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo))
                    (cons 'b (hud-modeline--make-segment :fn #'hud-modeline--test-seg-bar
                                                         :enabled nil))
                    (cons 'c (hud-modeline--make-segment :fn #'hud-modeline--test-seg-bar)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "foo"))
              ((symbol-function 'hud-modeline--test-seg-bar) (lambda () "bar")))
      (should (equal "foo bar" (hud-modeline--render-segments segs))))))

(ert-deftest hud-modeline--render-segments-skips-nil-return ()
  "render-segments skips segments whose function returns nil."
  (let ((segs (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo))
                    (cons 'b (hud-modeline--make-segment :fn #'hud-modeline--test-seg-nil))
                    (cons 'c (hud-modeline--make-segment :fn #'hud-modeline--test-seg-bar)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "foo"))
              ((symbol-function 'hud-modeline--test-seg-nil) (lambda () nil))
              ((symbol-function 'hud-modeline--test-seg-bar) (lambda () "bar")))
      (should (equal "foo bar" (hud-modeline--render-segments segs))))))

(ert-deftest hud-modeline--render-segments-empty-alist ()
  "render-segments returns empty string for an empty alist."
  (should (equal "" (hud-modeline--render-segments '()))))

(ert-deftest hud-modeline--render-segments-all-nil ()
  "render-segments returns empty string when all segment functions return nil."
  (let ((segs (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-nil)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-nil) (lambda () nil)))
      (should (equal "" (hud-modeline--render-segments segs))))))

(ert-deftest hud-modeline--render-segments-keys-ignored ()
  "render-segments keys are symbols for lookup only; they do not appear in output."
  (let ((segs (list (cons 'my-custom-segment
                          (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "content")))
      (let ((result (hud-modeline--render-segments segs)))
        (should (equal "content" result))
        (should-not (string-match-p "my-custom-segment" result))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Segment management API

(defun hud-modeline--test-seg-alist (&rest pairs)
  "Build a segment alist from PAIRS of (KEY FN &optional ENABLED).
ENABLED defaults to t when omitted."
  (seq-map (lambda (pair)
             (cons (car pair)
                   (hud-modeline--make-segment
                    :fn (cadr pair)
                    :enabled (if (cddr pair) (caddr pair) t))))
           pairs))

(ert-deftest hud-modeline--override-segment-replaces-function ()
  "`hud-modeline-override-segment' updates the fn field of the segment struct."
  (let ((hud-modeline-left-segments
         (hud-modeline--test-seg-alist '(state hud-modeline--state-segment))))
    (hud-modeline-override-segment 'hud-modeline-left-segments 'state #'hud-modeline--pad)
    (should (eq #'hud-modeline--pad
                (hud-modeline-segment-fn (map-elt hud-modeline-left-segments 'state))))))

(ert-deftest hud-modeline--disable-segment-sets-enabled-nil ()
  "`hud-modeline-disable-segment' sets the segment's enabled field to nil."
  (let ((hud-modeline-left-segments
         (hud-modeline--test-seg-alist '(state hud-modeline--state-segment))))
    (hud-modeline-disable-segment 'hud-modeline-left-segments 'state)
    (should (null (hud-modeline-segment-enabled
                   (map-elt hud-modeline-left-segments 'state))))))

(ert-deftest hud-modeline--enable-segment-restores-enabled ()
  "`hud-modeline-enable-segment' sets the segment's enabled field back to non-nil."
  (let ((hud-modeline-left-segments
         (hud-modeline--test-seg-alist '(state hud-modeline--state-segment))))
    (hud-modeline-disable-segment 'hud-modeline-left-segments 'state)
    (hud-modeline-enable-segment  'hud-modeline-left-segments 'state)
    (should (hud-modeline-segment-enabled
             (map-elt hud-modeline-left-segments 'state)))))

(ert-deftest hud-modeline--disabled-segment-absent-from-output ()
  "A segment with enabled=nil contributes nothing to the rendered mode line."
  (let ((hud-modeline-left-segments
         (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo))
               (cons 'b (hud-modeline--make-segment :fn #'hud-modeline--test-seg-bar
                                                    :enabled nil))
               (cons 'c (hud-modeline--make-segment :fn #'hud-modeline--test-seg-bar)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "foo"))
              ((symbol-function 'hud-modeline--test-seg-bar) (lambda () "bar")))
      (should (equal "foo bar"
                     (hud-modeline--render-segments hud-modeline-left-segments))))))

(ert-deftest hud-modeline--override-segment-affects-rendering ()
  "An overridden segment's new function is used during rendering."
  (let ((hud-modeline-left-segments
         (hud-modeline--test-seg-alist '(foo hud-modeline--test-seg-foo)
                                       '(sep hud-modeline--test-seg-bar))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "foo"))
              ((symbol-function 'hud-modeline--test-seg-bar) (lambda () "old")))
      (hud-modeline-override-segment 'hud-modeline-left-segments 'sep
                                     #'hud-modeline--test-custom-sep)
      (cl-letf (((symbol-function 'hud-modeline--test-custom-sep) (lambda () "---")))
        (should (string-match-p "---"
                                (hud-modeline--render-segments hud-modeline-left-segments)))))))

(ert-deftest hud-modeline--left-segments-has-required-keys ()
  "Live left segments alist contains all expected keys."
  (seq-do (lambda (key)
            (should (assq key hud-modeline-left-segments)))
          '(state agent-quota icon buffer-name separator modes)))

(ert-deftest hud-modeline--agent-quota-segment-placed-after-state ()
  "The agent-quota segment sits between state and icon and delegates safely."
  (let ((keys (seq-map #'car hud-modeline-left-segments)))
    (should (= (1+ (seq-position keys 'state))
               (seq-position keys 'agent-quota))))
  (cl-letf (((symbol-function 'agent-shell-quota-buffer-segment)
             (lambda () "93%/22%")))
    (should (equal "93%/22%" (hud-modeline--agent-quota-segment)))))

(ert-deftest hud-modeline--logx-segment-icon-and-fallback ()
  "The logx segment renders a gear icon or LGX fallback and binds popup actions."
  (cl-letf (((symbol-function 'logx-view-popup) (lambda (&optional _) (interactive)))
            ((symbol-function 'logx-show-logs) (lambda (&optional _) (interactive))))
    (let ((hud-modeline-icons nil))
      (let* ((seg (hud-modeline--logx-segment))
             (km (get-text-property 0 'local-map seg)))
        (should (equal (substring-no-properties seg) "LGX"))
        (should (eq (lookup-key km [mode-line mouse-1]) 'logx-view-popup))
        (should (eq (lookup-key km [mode-line mouse-3]) 'logx-show-logs))))
    (let ((hud-modeline-icons t))
      (cl-letf (((symbol-function 'nerd-icons-codicon)
                 (lambda (name &rest _)
                   (should (equal name "nf-cod-gear"))
                   "GEAR")))
        (should (equal (substring-no-properties (hud-modeline--logx-segment))
                       "GEAR")))
      (cl-letf (((symbol-function 'nerd-icons-codicon)
                 (lambda (&rest _) (error "missing icon"))))
        (should (equal (substring-no-properties (hud-modeline--logx-segment))
                       "LGX"))))))

(ert-deftest hud-modeline--right-segments-has-required-keys ()
  "Live right segments alist contains the misc key."
  (should (assq 'misc hud-modeline-right-segments)))

(ert-deftest hud-modeline--misc-excludes-desktop-indicator ()
  "The misc segment filters desktop and quota while preserving other global entries."
  (let ((global-mode-string '((:eval (sprite-desktop--indicator-string))
                              agent-shell-quota--mode-line
                              " battery"))
        (mode-line-misc-info '((global-mode-string ("" global-mode-string)))))
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (format &rest _) (prin1-to-string format))))
      (let ((misc (hud-modeline--misc-segment)))
        (should-not (string-search "sprite-desktop--indicator-string" misc))
        (should-not (string-search "agent-shell-quota--mode-line" misc))
        (should (string-search "battery" misc))))))

(ert-deftest hud-modeline--quota-right-segment-icon-and-fallback ()
  "The right quota segment is independent of left agent-quota and uses AQ fallback."
  (should (assq 'agent-quota hud-modeline-left-segments))
  (should (assq 'quota hud-modeline-right-segments))
  (cl-letf (((symbol-function 'agent-shell-quota) (lambda () (interactive)))
            ((symbol-function 'agent-shell-quota-dispatch) (lambda () (interactive)))
            ((symbol-function 'agent-shell-quota--mode-line-segment)
             (lambda () (propertize "quota" 'help-echo "Capacity: Agy:22%"))))
    (let ((hud-modeline-icons nil))
      (let* ((seg (hud-modeline--quota-segment))
             (km (get-text-property 0 'local-map seg)))
        (should (equal (substring-no-properties seg) "AQ"))
        (should (equal (get-text-property 0 'help-echo seg) "Capacity: Agy:22%"))
        (should (eq (lookup-key km [mode-line mouse-1]) 'agent-shell-quota))
        (should (eq (lookup-key km [mode-line mouse-3]) 'agent-shell-quota-dispatch))))
    (let ((hud-modeline-icons t))
      (cl-letf (((symbol-function 'nerd-icons-codicon)
                 (lambda (name &rest _)
                   (should (equal name "nf-cod-dashboard"))
                   "DASH")))
        (should (equal (substring-no-properties (hud-modeline--quota-segment))
                       "DASH"))))))

(ert-deftest hud-modeline--agent-queue-segment-icon-and-fallback ()
  "The agent-queue segment renders an icon or ASQ fallback and binds queue actions."
  (should (assq 'agent-queue hud-modeline-right-segments))
  (cl-letf (((symbol-function 'agent-shell-queue-buffer-open) (lambda () (interactive)))
            ((symbol-function 'agent-shell-menu-dispatch) (lambda () (interactive))))
    (let ((hud-modeline-icons nil))
      (let* ((seg (hud-modeline--agent-queue-segment))
             (km (get-text-property 0 'local-map seg)))
        (should (equal (substring-no-properties seg) "ASQ"))
        (should (eq (lookup-key km [mode-line mouse-1]) 'agent-shell-queue-buffer-open))
        (should (eq (lookup-key km [mode-line mouse-3]) 'agent-shell-menu-dispatch))))
    (let ((hud-modeline-icons t))
      (cl-letf (((symbol-function 'nerd-icons-codicon)
                 (lambda (name &rest _)
                   (should (equal name "nf-cod-list_ordered"))
                   "QUEUE")))
        (should (equal (substring-no-properties (hud-modeline--agent-queue-segment))
                       "QUEUE"))))))

(ert-deftest hud-modeline--dash-segments-order-icon-and-fallback ()
  "Magit-dash leads the right-side utility buttons ahead of denote-dash and quota."
  (let ((keys (seq-map #'car hud-modeline-right-segments)))
    (should (< (seq-position keys 'misc)
               (seq-position keys 'magit-dash)))
    (should (< (seq-position keys 'magit-dash)
               (seq-position keys 'denote-dash)))
    (should (< (seq-position keys 'denote-dash)
               (seq-position keys 'quota))))
  (cl-letf (((symbol-function 'denote-dash) (lambda () (interactive)))
            ((symbol-function 'denote-dash-dispatch) (lambda () (interactive)))
            ((symbol-function 'magit-dash-open) (lambda () (interactive)))
            ((symbol-function 'magit-dash-open-registered-repo) (lambda () (interactive))))
    (let ((hud-modeline-icons nil))
      (let* ((dseg (hud-modeline--denote-dash-segment))
             (dkm (get-text-property 0 'local-map dseg))
             (mseg (hud-modeline--magit-dash-segment))
             (mkm (get-text-property 0 'local-map mseg)))
        (should (equal (substring-no-properties dseg) "DD"))
        (should (eq (lookup-key dkm [mode-line mouse-1]) 'denote-dash))
        (should (eq (lookup-key dkm [mode-line mouse-3]) 'denote-dash-dispatch))
        (should (equal (substring-no-properties mseg) "MD"))
        (should (eq (lookup-key mkm [mode-line mouse-1]) 'magit-dash-open))
        (should (eq (lookup-key mkm [mode-line mouse-3]) 'magit-dash-open-registered-repo))))
    (let ((hud-modeline-icons t))
      (cl-letf (((symbol-function 'nerd-icons-codicon)
                 (lambda (name &rest _) name)))
        (should (equal (substring-no-properties (hud-modeline--denote-dash-segment))
                       "nf-cod-notebook"))
        (should (equal (substring-no-properties (hud-modeline--magit-dash-segment))
                       "nf-cod-source_control"))))))

(ert-deftest hud-modeline--org-agenda-and-capture-segments ()
  "Org-agenda shows only in Org buffers; org-capture shows everywhere."
  (let ((keys (seq-map #'car hud-modeline-right-segments)))
    (should (< (seq-position keys 'denote-dash)
               (seq-position keys 'org-agenda)))
    (should (< (seq-position keys 'org-agenda)
               (seq-position keys 'org-capture)))
    (should (< (seq-position keys 'org-capture)
               (seq-position keys 'quota))))
  (cl-letf (((symbol-function 'orgx-agenda-view) (lambda () (interactive)))
            ((symbol-function 'orgx-capture) (lambda (&optional _ _) (interactive)))
            ((symbol-function 'orgx-capture-shell-toggle) (lambda () (interactive))))
    ;; Non-org buffer: agenda hidden, capture visible
    (with-temp-buffer
      (should-not (hud-modeline--org-agenda-segment))
      (let ((hud-modeline-icons nil))
        (let* ((cseg (hud-modeline--org-capture-segment))
               (ckm (get-text-property 0 'local-map cseg)))
          (should (equal (substring-no-properties cseg) "OC"))
          (should (eq (lookup-key ckm [mode-line mouse-1]) 'orgx-capture-shell-toggle))
          (should (eq (lookup-key ckm [mode-line mouse-3]) 'orgx-capture)))))
    ;; Org buffer: agenda visible with org-mode icon or OA fallback
    (require 'org)
    (with-temp-buffer
      (org-mode)
      (let ((hud-modeline-icons nil))
        (let* ((aseg (hud-modeline--org-agenda-segment))
               (akm (get-text-property 0 'local-map aseg)))
          (should (equal (substring-no-properties aseg) "OA"))
          (should (eq (lookup-key akm [mode-line mouse-1]) 'orgx-agenda-view))
          (should (eq (lookup-key akm [mode-line mouse-3])
                      'hud-modeline--switch-recent-agenda-buffer))))
      (let ((hud-modeline-icons t))
        (cl-letf (((symbol-function 'nerd-icons-icon-for-mode)
                   (lambda (mode &rest _)
                     (should (eq mode 'org-mode))
                     "ORG-ICON"))
                  ((symbol-function 'nerd-icons-codicon)
                   (lambda (name &rest _)
                     (should (equal name "nf-cod-edit"))
                     "CAP-ICON")))
          (should (equal (substring-no-properties (hud-modeline--org-agenda-segment))
                         "ORG-ICON"))
          (should (equal (substring-no-properties (hud-modeline--org-capture-segment))
                         "CAP-ICON")))))))

(ert-deftest hud-modeline--switch-recent-agenda-buffer-uses-latest ()
  "Right-click switches to most recent org-agenda-mode buffer, else opens ACR."
  (let ((agenda-buf (generate-new-buffer " *test-agenda*"))
        opened-acr popped)
    (unwind-protect
        (progn
          (with-current-buffer agenda-buf
            (setq major-mode 'org-agenda-mode))
          (cl-letf (((symbol-function 'buffer-list) (lambda (&optional _) (list agenda-buf)))
                    ((symbol-function 'pop-to-buffer) (lambda (b &rest _) (setq popped b)))
                    ((symbol-function 'orgx-agenda-view) (lambda () (interactive) (setq opened-acr t))))
            (hud-modeline--switch-recent-agenda-buffer)
            (should (eq popped agenda-buf))
            (should-not opened-acr))
          (cl-letf (((symbol-function 'buffer-list) (lambda (&optional _) nil))
                    ((symbol-function 'orgx-agenda-view) (lambda () (interactive) (setq opened-acr t))))
            (hud-modeline--switch-recent-agenda-buffer)
            (should opened-acr)))
      (kill-buffer agenda-buf))))

(ert-deftest hud-modeline--misc-renders-symbol-global-mode-entry ()
  "A symbol entry in `global-mode-string' stays directly under \"\" after exclusion."
  (let* ((hud-modeline--test-global-sym '(:eval "quota 1m"))
         (global-mode-string '((:eval (sprite-desktop--indicator-string))
                               hud-modeline--test-global-sym))
         (mode-line-misc-info '((global-mode-string ("" global-mode-string))))
         (hud-modeline-show-org-title nil))
    (put 'hud-modeline--test-global-sym 'risky-local-variable t)
    (should (equal '((global-mode-string ("" hud-modeline--test-global-sym)))
                   (hud-modeline--misc-entries)))
    (unless noninteractive
      (should (equal "quota 1m" (hud-modeline--misc-segment))))))

(ert-deftest hud-modeline--desktop-uses-small-indicator ()
  "The desktop segment replaces the tall hourglass while preserving progress."
  (cl-letf (((symbol-function 'sprite-desktop--indicator-string)
             (lambda () " ⧗ desktop 4/10")))
    (should (equal " * desktop 4/10" (hud-modeline--desktop-segment)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--action-map & segment actions

(ert-deftest hud-modeline--action-map-vc-defaults-to-magit-dispatch ()
  "When magit-dispatch is fboundp, 'vc action defaults to magit-dispatch."
  (let ((hud-modeline--action-keymaps nil))
    (cl-letf (((symbol-function 'magit-dispatch) (lambda () (interactive))))
      (let ((map (hud-modeline--action-map 'vc)))
        (should (keymapp map))
        (should (eq (lookup-key map [mode-line mouse-1]) 'magit-dispatch))))))

(ert-deftest hud-modeline--action-map-vc-nil-when-unbound ()
  "When magit-dispatch is not bound, 'vc action returns nil."
  (let ((hud-modeline--action-keymaps nil)
        (orig-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (sym)
                 (if (eq sym 'magit-dispatch)
                     nil
                   (funcall orig-fboundp sym)))))
      (should-not (hud-modeline--action-map 'vc)))))

(ert-deftest hud-modeline--action-map-prefers-explicit-action ()
  "Explicitly registered segment action overrides defaults."
  (let ((hud-modeline--action-keymaps nil))
    (hud-modeline-set-segment-action 'vc #'ignore)
    (let ((map (hud-modeline--action-map 'vc)))
      (should (keymapp map))
      (should (eq (lookup-key map [mode-line mouse-1]) #'ignore)))))

(ert-deftest hud-modeline--action-map-icon-nil-by-default ()
  "When no action is registered, 'icon action returns nil."
  (let ((hud-modeline--action-keymaps nil))
    (should-not (hud-modeline--action-map 'icon))))

(ert-deftest hud-modeline--action-map-icon-honors-registered-action ()
  "Explicitly registered 'icon action creates and returns the mouse-1 keymap."
  (let ((hud-modeline--action-keymaps nil))
    (hud-modeline-set-segment-action 'icon #'ignore)
    (let ((map (hud-modeline--action-map 'icon)))
      (should (keymapp map))
      (should (eq (lookup-key map [mode-line mouse-1]) #'ignore)))))

(ert-deftest hud-modeline--action-map-supports-custom-help-echo ()
  "`hud-modeline-set-segment-action' stores and retrieves custom help-echo."
  (let ((hud-modeline--action-keymaps nil)
        (hud-modeline--action-help-echos nil))
    (hud-modeline-set-segment-action 'icon #'ignore "custom tooltip")
    (should (equal "custom tooltip" (hud-modeline--action-help-echo 'icon "default")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--pad

(ert-deftest hud-modeline--pad-adds-leading-space ()
  "hud-modeline--pad adds a leading space when none is present."
  (should (equal " foo" (hud-modeline--pad "foo" t))))

(ert-deftest hud-modeline--pad-no-double-leading-space ()
  "hud-modeline--pad does not add a second leading space."
  (should (equal " foo" (hud-modeline--pad " foo" t))))

(ert-deftest hud-modeline--pad-adds-trailing-space ()
  "hud-modeline--pad adds a trailing space when none is present."
  (should (equal "foo " (hud-modeline--pad "foo" nil))))

(ert-deftest hud-modeline--pad-no-double-trailing-space ()
  "hud-modeline--pad does not add a second trailing space."
  (should (equal "foo " (hud-modeline--pad "foo " nil))))

(ert-deftest hud-modeline--escape-percent-preserves-properties ()
  "Escaping `%' doubles percent signs and preserves text properties."
  (let* ((km (make-sparse-keymap))
         (input (concat (propertize "91%" 'face 'success 'local-map km)
                        (propertize "/" 'local-map km)
                        (propertize "22%" 'face 'warning 'local-map km)))
         (escaped (hud-modeline--escape-percent input)))
    (should (equal (substring-no-properties escaped) "91%%/22%%"))
    (should (eq (get-text-property 2 'face escaped) 'success))
    (should (eq (get-text-property 3 'local-map escaped) km))
    (should (eq (get-text-property 7 'face escaped) 'warning))
    (should (equal " 91%%/22%%" (hud-modeline--pad input t)))
    (unless noninteractive
      (should (equal "91%/22%"
                     (substring-no-properties
                      (format-mode-line `((:eval ,escaped)))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--buffer-name

(ert-deftest hud-modeline--buffer-name-renamed-shows-full-name ()
  "When the buffer has been explicitly renamed, show the full buffer name.
Regression: hud-modeline was showing the project-relative file path for
renamed buffers (e.g. those renamed by denote-rename-buffer-mode) because
it preferred file-relative-name whenever projectile was active."
  (with-temp-buffer
    (setq-local buffer-file-name
                "/home/user/notes/20260702T123456--my-title__tag.md")
    (rename-buffer "my-title <tag>" t)
    (cl-letf (((symbol-function 'projectile-project-root)
               (lambda () "/home/user/notes/"))
              ((symbol-function 'projectile-mode) (lambda () t)))
      (let* ((result (hud-modeline--buffer-name-segment))
             (text (substring-no-properties result)))
        (should (equal "my-title <tag>" text))))))

(ert-deftest hud-modeline--buffer-name-unrenamed-uses-relative-path ()
  "When buffer name matches file basename and projectile provides a root,
show the project-relative file path."
  (with-temp-buffer
    (setq-local buffer-file-name "/home/user/proj/src/foo.el")
    (rename-buffer "foo.el" t)
    (let ((projectile-mode 1))
      (cl-letf (((symbol-function 'projectile-project-root)
                 (lambda () "/home/user/proj/"))
                ((symbol-function 'fboundp)
                 (lambda (sym)
                   (if (eq sym 'projectile-project-root)
                       t
                     (funcall #'fboundp sym)))))
        (let* ((result (hud-modeline--buffer-name-segment))
               (text (substring-no-properties result)))
          (should (equal "src/foo.el" text)))))))

(ert-deftest hud-modeline--buffer-name-no-file-uses-buffer-name ()
  "Scratch and other non-file buffers use buffer-name directly."
  (with-temp-buffer
    (let* ((result (hud-modeline--buffer-name-segment))
           (text (substring-no-properties result)))
      (should (equal (buffer-name) text)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--left / hud-modeline--right padding

(ert-deftest hud-modeline--left-has-leading-space ()
  "`hud-modeline--left' output begins with a space."
  (let ((hud-modeline-left-segments
         (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "content")))
      (should (string-prefix-p " " (hud-modeline--left))))))

(ert-deftest hud-modeline--right-has-trailing-space ()
  "`hud-modeline--right' output ends with a space."
  (let ((hud-modeline-right-segments
         (list (cons 'a (hud-modeline--make-segment :fn #'hud-modeline--test-seg-foo)))))
    (cl-letf (((symbol-function 'hud-modeline--test-seg-foo) (lambda () "content")))
      (should (string-suffix-p " " (hud-modeline--right))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline-format structure
;;
;; hud-modeline-format must be a list-of-constructs so that packages like
;; anzu that prepend to `mode-line-format' via `cons' get a proper list.
;; Right-alignment is delegated to `mode-line-format-right-align'.

(ert-deftest hud-modeline--format-is-list-with-right-align ()
  "hud-modeline-format is a list containing mode-line-format-right-align.
The symbol must appear between the left and right :eval constructs so that
Emacs right-aligns the right side without any manual width calculation."
  (should (listp hud-modeline-format))
  (should (memq 'mode-line-format-right-align hud-modeline-format))
  (should (equal (car hud-modeline-format) '(:eval (hud-modeline--left))))
  (should (equal (car (last hud-modeline-format)) '(:eval (hud-modeline--right)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--icon error handling

(ert-deftest hud-modeline--icon-returns-nil-on-nerd-icons-error ()
  "`hud-modeline--icon' returns nil when `nerd-icons-icon-for-buffer' signals an error.
Regression: a missing icon name (e.g. nf-cod-list-ordered) previously propagated
an unhandled error through the mode-line :eval form, silencing the entire modeline."
  (let ((hud-modeline-icons t)
        (hud-modeline--icon-cache nil))
    (cl-letf (((symbol-function 'nerd-icons-icon-for-buffer)
               (lambda () (error "Unable to find icon with name 'nf-cod-list-ordered' in icon set 'codicon'"))))
      (should (null (hud-modeline--icon-segment))))))

(ert-deftest hud-modeline--icon-caches-none-sentinel-on-error ()
  "`hud-modeline--icon' caches `none' sentinel after an error so subsequent calls skip the lookup."
  (let ((hud-modeline-icons t)
        (hud-modeline--icon-cache nil))
    (cl-letf (((symbol-function 'nerd-icons-icon-for-buffer)
               (lambda () (error "icon lookup failed"))))
      (hud-modeline--icon-segment)
      (should (eq 'none hud-modeline--icon-cache)))))

(ert-deftest hud-modeline--icon-segment-attaches-action-map ()
  "`hud-modeline--icon-segment' attaches local-map, mouse-face, and help-echo when action is set."
  (let ((hud-modeline-icons t)
        (hud-modeline--icon-cache nil)
        (hud-modeline--action-keymaps nil)
        (hud-modeline--action-help-echos nil))
    (hud-modeline-set-segment-action 'icon #'ignore "icon tooltip")
    (cl-letf (((symbol-function 'nerd-icons-icon-for-buffer)
               (lambda () (copy-sequence ""))))
      (let* ((rendered (hud-modeline--icon-segment))
             (map (get-text-property 0 'local-map rendered)))
        (should (equal rendered ""))
        (should (keymapp map))
        (should (eq (lookup-key map [mode-line mouse-1]) #'ignore))
        (should (eq 'mode-line-highlight (get-text-property 0 'mouse-face rendered)))
        (should (equal "icon tooltip" (get-text-property 0 'help-echo rendered)))))))

(ert-deftest hud-modeline--icon-segment-no-action-map-by-default ()
  "`hud-modeline--icon-segment' does not attach local-map when no action is registered."
  (let ((hud-modeline-icons t)
        (hud-modeline--icon-cache nil)
        (hud-modeline--action-keymaps nil))
    (cl-letf (((symbol-function 'nerd-icons-icon-for-buffer)
               (lambda () (copy-sequence ""))))
      (let ((rendered (hud-modeline--icon-segment)))
        (should (equal rendered ""))
        (should-not (get-text-property 0 'local-map rendered))))))

(ert-deftest hud-modeline--icon-segment-mode-menus ()
  "Mode-specific icon menus attach dispatch and tooltip in matching modes."
  (let ((hud-modeline-icons t)
        (hud-modeline--icon-cache nil)
        (hud-modeline--action-keymaps nil)
        (hud-modeline--action-help-echos nil)
        called)
    (cl-letf (((symbol-function 'nerd-icons-icon-for-buffer)
               (lambda () (copy-sequence "ICON")))
              ((symbol-function 'agent-shell-menu-dispatch)
               (lambda () (interactive) (setq called 'agent-menu)))
              ((symbol-function 'agent-shell-help-menu)
               (lambda () (interactive) (setq called 'agent-help)))
              ((symbol-function 'orgx-capture-shell-transient)
               (lambda () (interactive) (setq called 'capture))))
      (with-temp-buffer
        (setq major-mode 'agent-shell-mode)
        (let* ((rendered (hud-modeline--icon-segment))
               (map (get-text-property 0 'local-map rendered)))
          (should (eq (lookup-key map [mode-line mouse-1]) #'hud-modeline-icon-dispatch))
          (should (equal (get-text-property 0 'help-echo rendered) "Agent-shell menu"))
          (should (equal (hud-modeline-icon-help-echo) "Agent-shell menu"))
          (hud-modeline-icon-dispatch)
          (should (eq called 'agent-menu))
          (cl-letf (((symbol-function 'agent-shell-menu-dispatch) nil))
            (hud-modeline-icon-dispatch)
            (should (eq called 'agent-help)))))
      (setq hud-modeline--icon-cache nil)
      (with-temp-buffer
        (setq major-mode 'orgx-capture-shell-mode)
        (let* ((rendered (hud-modeline--icon-segment))
               (map (get-text-property 0 'local-map rendered)))
          (should (eq (lookup-key map [mode-line mouse-1]) #'hud-modeline-icon-dispatch))
          (should (equal (get-text-property 0 'help-echo rendered) "Capture-shell menu"))
          (hud-modeline-icon-dispatch)
          (should (eq called 'capture)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--debug-segment

(ert-deftest hud-modeline--debug-segment-nil-when-both-off ()
  "No indicator is shown when neither debug flag is set."
  (let ((debug-on-error nil) (debug-on-quit nil))
    (should (null (hud-modeline--debug-segment)))))

(ert-deftest hud-modeline--debug-segment-shows-error-icon ()
  "An indicator appears when only `debug-on-error' is set."
  (let ((debug-on-error t) (debug-on-quit nil))
    (should (hud-modeline--debug-segment))))

(ert-deftest hud-modeline--debug-segment-shows-quit-icon ()
  "An indicator appears when only `debug-on-quit' is set."
  (let ((debug-on-error nil) (debug-on-quit t))
    (should (hud-modeline--debug-segment))))

(ert-deftest hud-modeline--debug-segment-shows-both-icons ()
  "Both flags set produce a longer indicator than either alone.
Regression: `debug-on-quit' previously had no companion indicator at all."
  (let ((error-only (let ((debug-on-error t) (debug-on-quit nil))
                      (length (hud-modeline--debug-segment))))
        (both (let ((debug-on-error t) (debug-on-quit t))
               (length (hud-modeline--debug-segment)))))
    (should (> both error-only))))

(ert-deftest hud-modeline--debug-flag-icon-binds-raise-backtrace ()
  "Clicking either flag's icon is bound to `hud-modeline--raise-backtrace',
not a flag-toggling command."
  (let* ((icon (hud-modeline--debug-flag-icon "nf-cod-bug" "bug" 'hud-modeline-error "help"))
         (map (get-text-property 0 'local-map icon)))
    (should (eq 'hud-modeline--raise-backtrace
                (lookup-key map [mode-line mouse-1])))))

(ert-deftest hud-modeline--raise-backtrace-no-buffer-message ()
  "With no *Backtrace* buffer, a message is shown instead of an error."
  (should-not (get-buffer "*Backtrace*"))
  (should (equal "No *Backtrace* buffer is currently active"
                 (hud-modeline--raise-backtrace))))

(ert-deftest hud-modeline--raise-backtrace-pops-existing-buffer ()
  "With a *Backtrace* buffer present, it is displayed."
  (let ((buf (get-buffer-create "*Backtrace*")))
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer)
                   (lambda (b) b)))
          (should (eq buf (hud-modeline--raise-backtrace))))
      (kill-buffer buf))))

(provide 'test-hud-modeline)
;;; test-hud-modeline.el ends here

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Underline suppression & theme hooks

(ert-deftest hud-modeline--theme-enable-suppresses-underlines ()
  "When a theme is enabled, `hud-modeline--on-theme-enable` re-suppresses underlines."
  (let ((hud-modeline-mode t))
    (set-face-attribute 'mode-line nil :underline "#123456")
    (set-face-attribute 'mode-line-active nil :underline "#123456")
    (hud-modeline--on-theme-enable 'some-theme)
    (should (null (face-attribute 'mode-line :underline nil t)))
    (should (null (face-attribute 'mode-line-active :underline nil t)))))

(ert-deftest hud-modeline--on-make-frame-suppresses-underlines ()
  "When a frame is created, `hud-modeline--on-make-frame` suppresses underlines on that frame."
  (let ((hud-modeline-mode t)
        (frame (selected-frame)))
    (set-face-attribute 'mode-line frame :underline "#abcdef")
    (hud-modeline--on-make-frame frame)
    (should (null (face-attribute 'mode-line :underline frame t)))))

(ert-deftest hud-modeline--mode-toggles-theme-and-frame-hooks ()
  "`hud-modeline-mode` adds/removes `enable-theme-functions` and `after-make-frame-functions`."
  (unwind-protect
      (progn
        (hud-modeline-mode 1)
        (should (memq #'hud-modeline--on-theme-enable enable-theme-functions))
        (should (memq #'hud-modeline--on-make-frame after-make-frame-functions))
        (hud-modeline-mode -1)
        (should-not (memq #'hud-modeline--on-theme-enable enable-theme-functions))
        (should-not (memq #'hud-modeline--on-make-frame after-make-frame-functions)))
    (hud-modeline-mode -1)))

(ert-deftest hud-modeline--lighter-specs-configured ()
  "`hud-modeline-mode' configures major mode name when enabled."
  (let ((hud-modeline-lighter-specs '((emacs-lisp-mode "EL" :major))))
    (unwind-protect
        (progn
          (hud-modeline-mode 1)
          (with-temp-buffer
            (emacs-lisp-mode)
            (should (equal "EL" (hud-modeline--major-mode)))))
      (hud-modeline-mode -1))))

(ert-deftest hud-modeline-org-title-misc-visibility ()
  "Show a distinct Org title in misc only when enabled."
  (require 'org)
  (should-not (eval (car (get 'hud-modeline-show-org-title 'standard-value))))
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Example title\n")
    (rename-buffer "Example title" t)
    (let ((hud-modeline-show-org-title nil)
          (mode-line-misc-info nil))
      (should-not (hud-modeline--misc-segment))
      (setq hud-modeline-show-org-title t)
      (should-not (hud-modeline--misc-segment))
      (rename-buffer "Different buffer" t)
      (should (equal "Example title  " (hud-modeline--misc-segment)))
      (erase-buffer)
      (should-not (hud-modeline--misc-segment)))))

(ert-deftest hud-modeline-org-title-updates-after-edit ()
  "The Org title follows edits and ignores non-Org buffers."
  (require 'org)
  (with-temp-buffer
    (insert "#+title: First title\n\nText\n")
    (should-not (hud-modeline--org-title))
    (org-mode)
    (should (equal "First title" (hud-modeline--org-title)))
    (goto-char (point-min))
    (search-forward "First title")
    (replace-match "Second title")
    (should (equal "Second title" (hud-modeline--org-title)))
    (erase-buffer)
    (should-not (hud-modeline--org-title))))

(ert-deftest hud-modeline--abbrev-lighter ()
  "The Abbrev lighter is shortened after setting lighter."
  (require 'abbrev)
  (let ((minor-mode-alist '((abbrev-mode " Abbrev"))))
    (hud-modeline-set-lighter (list (assq 'abbrev-mode hud-modeline-lighter-specs)))
    (should (equal (cadr (assq 'abbrev-mode minor-mode-alist)) " abb"))))

(ert-deftest hud-modeline--minor-mode-features ()
  "Minor mode specs wait for the features that define their modes."
  (seq-do (lambda (pair)
            (should (eq (nth 2 (assq (car pair) hud-modeline-lighter-specs))
                        (cdr pair))))
          '((abbrev-mode . abbrev) (emojify-mode . emojify)
            (telega-chat-auto-fill-mode . telega-chat)
            (diff-review-file-mode . diff-review)
            (slime-mode . slime) (slime-autodoc-mode . slime-autodoc))))

(ert-deftest hud-modeline--set-lighter-single-and-batch ()
  "`hud-modeline-set-lighter' configures individual and batch specs."
  (let ((hud-modeline-lighter-specs nil)
        (hud-modeline--saved-minor-lighters (make-hash-table :test #'eq))
        (minor-mode-alist '((abbrev-mode " Abbrev") (flycheck-mode " Flycheck"))))
    ;; Single spec via arguments
    (hud-modeline-set-lighter 'abbrev-mode " abb" 'abbrev)
    (should (equal (cadr (assq 'abbrev-mode minor-mode-alist)) " abb"))
    (should (equal (nth 1 (assq 'abbrev-mode hud-modeline-lighter-specs)) " abb"))
    ;; Batch spec
    (hud-modeline-set-lighter '((flycheck-mode " fc" flycheck)
                                (markdown-mode "md" :major)))
    (should (equal (cadr (assq 'flycheck-mode minor-mode-alist)) " fc"))
    (should (equal (nth 1 (assq 'markdown-mode hud-modeline-lighter-specs)) "md"))))

(ert-deftest hud-modeline--remove-lighter-restores-original ()
  "`hud-modeline-remove-lighter' restores the original minor mode lighter."
  (let ((hud-modeline-lighter-specs nil)
        (hud-modeline--saved-minor-lighters (make-hash-table :test #'eq))
        (minor-mode-alist '((abbrev-mode " Abbrev"))))
    (hud-modeline-set-lighter 'abbrev-mode " abb" 'abbrev)
    (should (equal (cadr (assq 'abbrev-mode minor-mode-alist)) " abb"))
    (hud-modeline-remove-lighter 'abbrev-mode)
    (should (equal (cadr (assq 'abbrev-mode minor-mode-alist)) " Abbrev"))
    (should-not (assq 'abbrev-mode hud-modeline-lighter-specs))))

(ert-deftest hud-modeline--mode-disable-restores-lighters ()
  "Disabling `hud-modeline-mode' restores modified minor mode lighters."
  (let ((minor-mode-alist '((abbrev-mode " Abbrev")))
        (hud-modeline-lighter-specs '((abbrev-mode " abb" abbrev))))
    (unwind-protect
        (progn
          (hud-modeline-mode 1)
          (should (equal (cadr (assq 'abbrev-mode minor-mode-alist)) " abb"))
          (hud-modeline-mode -1)
          (should (equal (cadr (assq 'abbrev-mode minor-mode-alist)) " Abbrev")))
      (hud-modeline-mode -1))))

(ert-deftest hud-modeline--string-keyed-major-mode-rename ()
  "String-keyed `:major' specs shorten dynamic `mode-name' values."
  (let ((hud-modeline-lighter-specs '(("Antigravity" "agy" :major))))
    (unwind-protect
        (with-temp-buffer
          (setq-local major-mode 'fundamental-mode)
          (setq-local mode-name "Antigravity")
          (hud-modeline-mode 1)
          (should (equal "agy" (hud-modeline--major-mode)))
          (should (equal '(hud-modeline-inhibit-major-mode "Antigravity" "agy")
                         mode-name))
          (let ((hud-modeline-inhibit-major-mode t))
            (should (equal "Antigravity" (hud-modeline--major-mode))))
          (hud-modeline-set-lighter "Antigravity" "AGY" :major)
          (should (equal "AGY" (hud-modeline--major-mode)))
          (hud-modeline-remove-lighter "Antigravity")
          (should (equal "Antigravity" mode-name)))
      (hud-modeline-mode -1))))

(ert-deftest hud-modeline--default-specs-shorten-agent-shell ()
  "Default specs shorten Antigravity and hide ask-steering and overmark."
  (should (equal '("Antigravity" "agy" :major)
                 (assoc "Antigravity" hud-modeline-lighter-specs)))
  (should (equal '(agent-shell-queue-ask-steering-mode nil agent-shell-queue-overload)
                 (assq 'agent-shell-queue-ask-steering-mode hud-modeline-lighter-specs)))
  (should (equal '(overmark-mode nil overmark)
                 (assq 'overmark-mode hud-modeline-lighter-specs))))

(ert-deftest hud-modeline--mode-hook-applies-pending-lighter ()
  "A late mode's hook applies its lighter once and removes the pending hook."
  (let ((minor-mode-alist nil)
        (overmark-mode-hook nil)
        (hud-modeline--pending-lighters nil)
        (hud-modeline-lighter-specs '((overmark-mode nil overmark))))
    (unwind-protect
        (progn
          (hud-modeline-mode 1)
          (should (memq #'hud-modeline--sync-minor-lighters
                        overmark-mode-hook))
          (push (list 'overmark-mode " Overmark") minor-mode-alist)
          (run-hooks 'overmark-mode-hook)
          (should-not (cadr (assq 'overmark-mode minor-mode-alist)))
          (should-not hud-modeline--pending-lighters)
          (should-not (memq #'hud-modeline--sync-minor-lighters
                            overmark-mode-hook))
          (hud-modeline-mode -1)
          (should (equal " Overmark"
                         (cadr (assq 'overmark-mode minor-mode-alist)))))
      (hud-modeline-mode -1))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; hud-modeline--review-segment

(ert-deftest hud-modeline--review-segment-nil-outside-review ()
  "The review segment returns nil when no diff-review buffer is associated."
  (cl-letf (((symbol-function 'diff-review--review-buffer) (lambda () nil)))
    (should-not (hud-modeline--review-segment))))

(ert-deftest hud-modeline--review-segment-renders-progress-and-open-threads ()
  "The review segment displays viewed file progress, open thread count, and mouse-1 action."
  (let ((hud-modeline--action-keymaps nil))
    (with-temp-buffer
      (let ((rev-buf (current-buffer))
            (viewed (make-hash-table :test #'equal))
            (c-open (make-hash-table :test #'equal))
            (c-done (make-hash-table :test #'equal)))
        (setf (map-elt viewed "a.el") "sha-a")
        (setf (map-elt viewed "b.el") "stale-sha")
        (setf (map-elt c-open "resolved") :false)
        (setf (map-elt c-done "resolved") t)
        (setq-local diff-review--files
                    (vector '(:path "a.el" :hash "sha-a")
                            '(:path "b.el" :hash "sha-b")
                            '(:path "c.el" :hash "sha-c")))
        (setq-local diff-review--viewed viewed)
        (setq-local diff-review--comments (vector c-open c-done))
        (cl-letf (((symbol-function 'diff-review--review-buffer)
                   (lambda () rev-buf))
                  ((symbol-function 'diff-review-overview)
                   (lambda () (interactive))))
          (let* ((seg (hud-modeline--review-segment))
                 (plain (substring-no-properties seg))
                 (km (get-text-property 0 'local-map seg)))
            (should (equal plain "Rev 1/3 ◆1 "))
            (should (keymapp km))
            (should (eq (lookup-key km [mode-line mouse-1])
                        'diff-review-overview))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Position and minor-mode filtering

(ert-deftest hud-modeline--position-hidden-in-comint-and-compilation ()
  "The position segment is hidden in comint, compilation, and derived modes,
while buffer-size remains visible."
  (require 'comint)
  (require 'compile)
  (require 'shell)
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (stringp (hud-modeline--position-segment)))
    (should (stringp (hud-modeline--buffer-size-segment))))
  (dolist (mode '(comint-mode shell-mode compilation-mode grep-mode))
    (with-temp-buffer
      (funcall mode)
      (should-not (hud-modeline--position-segment))
      (should (stringp (hud-modeline--buffer-size-segment)))))
  (with-temp-buffer
    (comint-mode)
    (let ((hud-modeline-position-excluded-modes nil))
      (should (stringp (hud-modeline--position-segment))))))

(ert-deftest hud-modeline--minor-mode-alist-hides-visual-line-in-comint ()
  "Visual line mode lighter is excluded in comint and derived modes only."
  (require 'comint)
  (require 'shell)
  (let ((minor-mode-alist '((visual-line-mode " wr") (abbrev-mode " abb"))))
    (with-temp-buffer
      (emacs-lisp-mode)
      (should (equal '("" minor-mode-alist)
                     (hud-modeline--minor-mode-alist))))
    (dolist (mode '(comint-mode shell-mode))
      (with-temp-buffer
        (funcall mode)
        (let ((construct (hud-modeline--minor-mode-alist)))
          (should (equal "" (car construct)))
          (should-not (assq 'visual-line-mode (cdr construct)))
          (should (assq 'abbrev-mode (cdr construct))))))
    (unless noninteractive
      (with-temp-buffer
        (comint-mode)
        (visual-line-mode 1)
        (abbrev-mode 1)
        (let ((rendered (substring-no-properties (hud-modeline--modes-segment))))
          (should-not (string-search "wr" rendered))
          (should (string-search "abb" rendered)))))))

(ert-deftest hud-modeline--settings-silences-default-help-echo ()
  "`hud-modeline-mode' disables `mode-line-default-help-echo' and restores it."
  (should (assq 'mode-line-default-help-echo hud-modeline-settings))
  (should-not (alist-get 'mode-line-default-help-echo hud-modeline-settings))
  (let ((saved (default-value 'mode-line-default-help-echo))
        (hud-modeline--saved-settings nil)
        (hud-modeline--saved-format nil))
    (unwind-protect
        (progn
          (set-default 'mode-line-default-help-echo 'mode-line-default-help-echo)
          (hud-modeline-mode 1)
          (should-not (default-value 'mode-line-default-help-echo))
          (hud-modeline-mode -1)
          (should (eq 'mode-line-default-help-echo
                      (default-value 'mode-line-default-help-echo))))
      (when hud-modeline-mode
        (hud-modeline-mode -1))
      (set-default 'mode-line-default-help-echo saved))))

(ert-deftest hud-modeline--segment-tooltips-avoid-mouse-prefixes ()
  "Built-in button tooltips describe actions without mouse-N prefixes."
  (let ((hud-modeline-icons nil)
        (hud-modeline--action-keymaps nil)
        (hud-modeline--action-help-echos nil)
        (debug-on-error t))
    (cl-letf (((symbol-function 'magit-dash-open) (lambda () (interactive)))
              ((symbol-function 'magit-dash-open-registered-repo) (lambda () (interactive)))
              ((symbol-function 'denote-dash) (lambda () (interactive)))
              ((symbol-function 'denote-dash-dispatch) (lambda () (interactive)))
              ((symbol-function 'orgx-capture) (lambda (&optional _ _) (interactive)))
              ((symbol-function 'orgx-capture-shell-toggle) (lambda () (interactive)))
              ((symbol-function 'logx-view-popup) (lambda (&optional _) (interactive)))
              ((symbol-function 'logx-show-logs) (lambda (&optional _) (interactive)))
              ((symbol-function 'agent-shell-queue-buffer-open) (lambda () (interactive)))
              ((symbol-function 'agent-shell-menu-dispatch) (lambda () (interactive)))
              ((symbol-function 'agent-shell-quota) (lambda () (interactive)))
              ((symbol-function 'agent-shell-quota-dispatch) (lambda () (interactive)))
              ((symbol-function 'agent-shell-quota--mode-line-segment) (lambda () nil)))
      (dolist (seg (list (hud-modeline--buffer-name-segment)
                         (hud-modeline--magit-dash-segment)
                         (hud-modeline--denote-dash-segment)
                         (hud-modeline--org-capture-segment)
                         (hud-modeline--quota-segment)
                         (hud-modeline--agent-queue-segment)
                         (hud-modeline--logx-segment)
                         (hud-modeline--debug-segment)))
        (let ((tip (get-text-property 0 'help-echo seg)))
          (should (stringp tip))
          (should (string-search "\n" tip))
          (should-not (string-match-p "mouse-[123]:" tip))))
      (unless noninteractive
        (with-temp-buffer
          (let* ((seg (hud-modeline--modes-segment))
                 (tip (get-text-property 1 'help-echo seg)))
            (should (stringp tip))
            (should-not (string-match-p "mouse-[123]:" tip))))))))
