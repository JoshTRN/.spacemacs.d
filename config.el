;;; init.el --- Spacemacs user configuration -*- lexical-binding: t; -*-
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           MISC-FUNCTIONS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(defun host-config-file ()
  (interactive)
  (unless (file-exists-p host-config-file)
    ;; create empty file
    (with-temp-buffer
      (write-file host-config-file)))
  (find-file host-config-file))

(defun correct-symbol-bounds (pretty-alist)
  "Prepend a TAB character to each symbol in this alist,
  this way compose-region called by prettify-symbols-mode
  will use the correct width of the symbols
  instead of the width measured by char-width." ;
  (mapcar #'(lambda (el)
              (setcdr el (string ?\t (cdr el)))
              el)
          pretty-alist))

(defun pretty-lambdas-haskell ()
  (font-lock-add-keywords
   nil `((,(concat "\\(" (regexp-quote "\\") "\\)")
          (0 (progn (compose-region (match-beginning 1) (match-end 1)
                                    ,(make-char 'greek-iso8859-7 107))
                    nil))))))

(defun disable-y-or-n-p (orig-fun &rest args)
  (cl-letf (((symbol-function 'y-or-n-p) #'(lambda (prompt) t)))
    (apply orig-fun args)))

(defun setup-indent (n)
  (setq javascript-indent-level n)
  (setq typescript-indent-level n)
  (setq js-indent-level n)
  (setq c-basic-offset n)
  (setq web-mode-markup-indent-offset n)
  (setq web-mode-css-indent-offset n)
  (setq web-mode-code-indent-offset n)
  (setq css-indent-offset n)
  (setq groovy-indent-offset n))

(defun pretty-print ()
  (interactive)
  (hl-line-mode -1)
  (visual-fill-column-mode 1)
  (visual-line-mode 1))

(defun pretty-print-header ()
  (interactive)
  (pretty-print)
  (setq-local face-remapping-alist '((header-line (:height 4.0) variable-pitch)))
  (setq header-line-format "")
  )

(defun insert-comment-heading (title)
  "Insert a centered comment heading with TITLE (forced uppercase)."
  (interactive "sHeading: ")
  (let* ((title (upcase title))
         (width 68)
         (border (make-string width ?━)) ;; heavy line ━ (U+2501)
         (padding (max 0 (/ (- width (length title)) 2)))
         (line (concat ";;" (make-string padding ?\s) title)))
    (insert ";; " border "\n")
    (insert line "\n")
    (insert ";; " border "\n")))

(defun insert-bash-comment-heading (title)
  "Insert a centered bash-style comment heading with TITLE (forced uppercase)."
  (interactive "sHeading: ")
  (let* ((title (upcase title))
         (width 68)
         (border (make-string width ?━))
         (padding (max 0 (/ (- width (length title)) 2)))
         (line (concat (make-string padding ?\s) title)))
    (insert "echo -e \"\\n" border "\"\n")
    (insert "echo \"" line "\"\n")
    (insert "echo -e \"" border "\\n\"\n")))

(defun insert-java-log-heading (title)
  "Insert a formatted Java log.info heading with TITLE (forced uppercase)."
  (interactive "sHeading: ")
  (let* ((width 68)
         (border (make-string width ?━)) ;; heavy line ━ (U+2501)
         (padding (max 0 (/ (- width (length title)) 2)))
         (spaced-title (concat (make-string padding ?\s) title))
         (border-line (concat "IQNOX: " border))
         (title-line (concat "IQNOX:" spaced-title)))
    (insert "log.info(")
    (insert "\"\"\"\n")
    (insert border-line "\n")
    (insert title-line "\n")
    (insert border-line "\n")
    (insert "\"\"\");\n")))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           AGENT-SHELL
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(defun agent-shell-fenced-block-p (text)
  "Non-nil when TEXT is already a single fenced code block.
The opening fence must start TEXT and its closing fence must end it,
so output that merely contains a fenced block still gets wrapped."
  (when (string-match "\\`\\(`\\{3,\\}\\|~\\{3,\\}\\)[^\n]*\n" text)
    (let* ((fence (match-string 1 text))
           (marker (substring fence 0 1))
           ;; A closing fence is at least as long as the opening one.
           (closing (concat "^[ \t]*" (regexp-quote fence)
                            (regexp-quote marker) "*[ \t]*$")))
      (and (string-match closing text (match-end 0))
           (= (match-end 0) (length text))))))

(defun agent-shell-stored-tool-call (tool-call-id)
  "Find TOOL-CALL-ID's stored tool call across agent-shell buffers."
  (catch 'found
    (dolist (buffer (buffer-list))
      (when-let* ((state (buffer-local-value 'agent-shell--state buffer))
                  (tool-call (map-nested-elt state
                                             (list :tool-calls tool-call-id))))
        (throw 'found tool-call)))))

(defun agent-shell-fence-output-language (acp-update)
  "Fence language for ACP-UPDATE's tool output, or nil.
The completed update carries no file path, so the tool call is looked
up by id in the shell buffers' state (the initial tool_call notification
stored its rawInput or title there).  The language is the file's major mode per
`auto-mode-alist' minus the -mode suffix, mirroring how the renderer
resolves it back (`agent-shell-markdown--resolve-lang-mode')."
  (when-let* ((tool-call-id (map-elt acp-update 'toolCallId))
              (tool-call (agent-shell-stored-tool-call tool-call-id))
              (path (or (map-nested-elt tool-call '(:raw-input file_path))
                        (map-nested-elt tool-call '(:raw-input path))
                        (map-nested-elt tool-call '(:raw-input notebook_path))
                        (map-nested-elt (seq-first (map-elt tool-call :locations))
                                        '(path))
                        ;; Codex sends locations on the initial tool_call,
                        ;; which some agent-shell versions do not retain.
                        ;; Its single-file read title also contains the path.
                        (let ((title (map-elt tool-call :title)))
                          (when (and (equal (map-elt tool-call :kind) "read")
                                     (stringp title)
                                     (string-match
                                      "\\`Read file '\\(.+\\)'\\'" title))
                            (match-string 1 title)))))
              (mode (assoc-default path auto-mode-alist #'string-match)))
    (when (consp mode)                  ; (mode . rest) entries
      (setq mode (car mode)))
    (when (symbolp mode)
      (string-remove-suffix
       "-mode" (string-remove-suffix "-ts-mode" (symbol-name mode))))))

(defun agent-shell-fence-output-advised (original &rest args)
  "Render tool output from ORIGINAL with ARGS as a literal code block."
  (let ((output (string-trim-right (apply original args))))
    (cond
     ((string-empty-p output)
      output)
     ;; Already fenced (Claude fences Read output itself, without a
     ;; language).  Label a bare opening fence with the detected
     ;; language so the block gets highlighting; leave a language the
     ;; agent chose alone.
     ((agent-shell-fenced-block-p output)
      (string-match "\\`\\(`\\{3,\\}\\|~\\{3,\\}\\)\\([^\n]*\\)" output)
      ;; Capture before the language lookup clobbers the match data.
      (let ((fence (match-string 1 output))
            (info (match-string 2 output))
            (rest (substring output (match-end 0))))
        (if (string-empty-p (string-trim info))
            (concat fence
                    (or (agent-shell-fence-output-language (car args))
                        "text")
                    rest)
          output)))
     (t
      ;; Make the fence longer than any backticks in the output.
      (let ((length 3)
            (position 0))
        (while (string-match "`+" output position)
          (setq length (max length (1+ (- (match-end 0)
                                          (match-beginning 0))))
                position (match-end 0)))
        (let ((fence (make-string length ?`))
              (language (or (agent-shell-fence-output-language (car args))
                            "text")))
          (concat fence language "\n" output "\n" fence)))))))

(with-eval-after-load 'agent-shell
  (advice-add 'agent-shell--tool-call-update-output-markdown
              :around #'agent-shell-fence-output-advised))

(defvar-local my-agent-shell-fonts-configured nil)

(defun my-agent-shell-variable-pitch ()
  "Use proportional prose and monospace code in this agent-shell buffer."
  (require 'face-remap)
  ;; Solaire puts its default-face remap ahead of variable-pitch, masking
  ;; the proportional font.  Opt this buffer out of its global activation
  ;; as well, so window changes and theme reloads cannot restore the clash.
  (setq-local solaire-mode-real-buffer-fn (lambda () t))
  (when (bound-and-true-p solaire-mode)
    (solaire-mode -1))
  (unless my-agent-shell-fonts-configured
    ;; Keep prose in Open Sans even when a host overrides variable-pitch.
    (face-remap-add-relative 'variable-pitch
                             '(:family "Open Sans" :height 140))
    ;; fixed-pitch also covers the ASCII-art welcome banner, which
    ;; inherits it but otherwise resolves to a mismatched fallback font.
    (dolist (face '(fixed-pitch
                    agent-shell-markdown-inline-code
                    agent-shell-markdown-source-block
                    agent-shell-markdown-source-block-language
                    agent-shell-markdown-table
                    agent-shell-markdown-table-header
                    agent-shell-markdown-table-border
                    agent-shell-markdown-table-zebra))
      (face-remap-add-relative face '(:family "Fira Code" :height 140)))
    (setq my-agent-shell-fonts-configured t))
  (variable-pitch-mode 1))

(dolist (hook '(agent-shell-mode-hook
                agent-shell-viewport-view-mode-hook
                agent-shell-viewport-edit-mode-hook))
  (add-hook hook #'my-agent-shell-variable-pitch))

;; Every agent banner but Codex's inherits fixed-pitch, which the remap
;; above covers.  Codex's is faced with a bare font-lock-doc-face, so
;; variable-pitch-mode garbles its circle — and the face itself cannot
;; be remapped wholesale, since the section-annotation and
;; viewport-prompt faces inherit it for prose.
(defun agent-shell-codex-banner-fixed-pitch (art)
  "Return the Codex banner ART re-faced so it aligns in fixed pitch."
  (propertize art 'font-lock-face
              '(:inherit (font-lock-doc-face fixed-pitch))))

(with-eval-after-load 'agent-shell-openai
  (advice-add 'agent-shell-openai--codex-ascii-art
              :filter-return #'agent-shell-codex-banner-fixed-pitch))

;; Also update existing buffers when this configuration is reloaded.
(dolist (buffer (buffer-list))
  (with-current-buffer buffer
    (when (derived-mode-p 'agent-shell-mode
                          'agent-shell-viewport-view-mode
                          'agent-shell-viewport-edit-mode)
      (my-agent-shell-variable-pitch))))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           MISC-SETTINGS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(setq-default
 fill-column 110
 highlight-indent-guides-character 9615
 visual-fill-column-center-text t
 visual-fill-column-width 130
 valign-fancy-bar t
 )

(setq
 scroll-margin 4
 git-gutter-fr:side 'left-fringe
 helm-move-to-line-cycle-in-source nil
 helm-swoop-speed-or-color t
 jit-lock-chunk-size 5000
 tab-width 2
 tree-sitter-hl-use-font-lock-keywords nil
 treemacs-position 'right
 treemacs-width 50
 vterm-max-scrollback 100000
 vterm-timer-delay 0.01
 ;; turn off auto resume layout on spacemacs restart SPC q r
 persp-auto-resume-time -1.0
 persp-auto-save-opt 0
 )

;; persp-mode saves the selected frame's window configuration on every
;; make-frame and restores it into frames on init/delete (helm popups
;; included), stamping stale layouts over live ones and erroring in
;; window-state-put.  Layouts aren't used here, so skip all of persp's
;; automatic window-conf save/restore.
(defun persp-skip-window-conf-save-restore (&rest _) t)
(with-eval-after-load 'persp-mode
  (add-hook 'persp-save-restore-window-conf-filter-functions
            #'persp-skip-window-conf-save-restore))

;; the spacemacs persp<->eyebrowse sync loads the layout's saved
;; eyebrowse workspace into the selected frame whenever persp-activate
;; runs -- including for popup frames (helm) -- repainting the parent
;; with a stale layout and erroring in window-state-put.  one layout in
;; use here: drop the sync, eyebrowse stays per-frame.
(with-eval-after-load 'eyebrowse
  (remove-hook 'persp-before-switch-functions
               #'spacemacs/update-eyebrowse-for-perspective)
  (remove-hook 'eyebrowse-post-window-switch-hook
               #'spacemacs/save-eyebrowse-for-perspective)
  (remove-hook 'persp-activated-functions
               #'spacemacs/load-eyebrowse-for-perspective)
  (remove-hook 'persp-before-save-state-to-file-functions
               #'spacemacs/update-eyebrowse-for-perspective)
  (remove-hook 'persp-after-load-state-functions
               #'spacemacs/load-eyebrowse-after-loading-layout))

;; the startup lists no longer include recents, so nothing loads recentf
;; before spacemacs' idle save timer clobbers the cache with an empty list
(recentf-mode)

(spacemacs/declare-prefix "oi" "Insert")
(spacemacs/set-leader-keys "oh" #'host-config-file)
(spacemacs/set-leader-keys "oih" #'insert-comment-heading)
(spacemacs/set-leader-keys "oie" #'emoji-search)
(spacemacs/set-leader-keys "oij" #'insert-java-log-heading)
(spacemacs/set-leader-keys "oF" #'finder)
(spacemacs/set-leader-keys "hdt" #'describe-text-properties)

;; override `describe-theme' because it's bound to hdT already
;; and I use `describe-text-properties' all the time.
(spacemacs/set-leader-keys "hdt" #'describe-text-properties)

(add-hook 'evil-insert-state-entry-hook (lambda () (blink-cursor-mode 1)))
(add-hook 'evil-insert-state-exit-hook (lambda () (blink-cursor-mode 0)))

(defun backward-delete-word (&optional arg)
  "Delete the previous ARG words without saving them to the kill ring."
  (interactive "p")
  (delete-region (point) (progn (backward-word (or arg 1)) (point))))

(global-set-key (kbd "<C-backspace>") #'backward-delete-word)
(with-eval-after-load 'evil
  (define-key evil-insert-state-map (kbd "<C-backspace>") #'backward-delete-word))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           ORG-FUNCTIONS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━


(defun org-babel-tangle-block()
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively 'org-babel-tangle)))

(defun org-modern-bullet-coloring ()
  "Color list bullets (+ - *) with a uniform muted purple."
  (font-lock-add-keywords
   nil
   '(("^[ \t]*\\([+*-]\\)\\s-" 1 'org-bullet-reface prepend))
   'append))

(defun setup-org-mode ()
  (org-modern-indent-mode)
  (set-face-attribute 'org-document-title nil :height 1.4 :weight 'bold)
  (set-face-attribute 'org-level-1 nil :height 1.3 :weight 'bold)
  (set-face-attribute 'org-level-2 nil :height 1.2 :weight 'bold)
  (set-face-attribute 'org-level-3 nil :height 1.1 :weight 'bold)
  (set-face-attribute 'org-level-4 nil :height 1.05)
  (set-face-attribute 'org-block nil :family "Monospace")
  (pretty-print-header)
  ;; This blank header is padding: use the buffer background, not the
  ;; theme's header-line background (which can match Solaire).
  (setq-local face-remapping-alist
              '((header-line (:height 4.0) variable-pitch default)))
  (org-fancy-priorities-mode)
  (org-indent-mode t)
  (setq global-hl-line-mode nil)
  (solaire-mode -1)
  )

(defun org-babel-copy-src-body ()
  "Copy only the body of the Org Babel source block at point, excluding the BEGIN/END lines.
Restores point to the original cursor position after copying."
  (interactive)
  (when (org-in-src-block-p)
    (let ((original-point (point)))
      (save-excursion
        (let* ((element (org-element-at-point))
               (body-begin (org-element-property :begin element))
               (body-end (org-element-property :end element)))
          (goto-char body-begin)
          (re-search-forward "^[ \t]*#\\+BEGIN_SRC[^\n]*\n" nil t)
          (let ((start (point)))
            (goto-char body-end)
            (re-search-backward "^[ \t]*#\\+END_SRC" nil t)
            (kill-ring-save start (point)))))
      (goto-char original-point)
      (message "Source block body copied."))))

(defun org-show-link-in-minibuffer ()
  "Display the actual Org hyperlink in the minibuffer when hovering over it.
Only runs in Org Mode buffers."
  (when (derived-mode-p 'org-mode) ;; Ensure it's an Org buffer
    (let ((context (org-element-context)))
      (when (eq (org-element-type context) 'link)
        (let ((raw-link (org-element-property :raw-link context)))
          (when raw-link
            (message "%s" (org-link-unescape raw-link))))))))

;; Enable it dynamically, but only in Org Mode buffers
(defun org-enable-hover-links ()
  "Enable displaying Org links in the minibuffer only in Org buffers."
  (when (derived-mode-p 'org-mode)
    (add-hook 'post-command-hook #'org-show-link-in-minibuffer nil t)))

(org-babel-do-load-languages
 'org-babel-load-languages
 '(
   (ditaa      . t)
   (haskell    . t)
   (http       . t)
   (java       . t)
   (js         . t)
   (latex      . t)
   (mermaid    . t)
   (python     . t)
   (shell      . t)
   (sql        . t)
   ))

(defun reset-org-capture-header-line ()
  "In `org-capture-mode` buffers, keep the default capture header line
but reset any face remapping applied elsewhere."
  (setq-local face-remapping-alist (assq-delete-all 'header-line face-remapping-alist)))

(defun org-babel-execute:typescript (body params)
  (let ((org-babel-js-cmd "npx ts-node < "))
    (org-babel-execute:js body params)))

(defalias 'org-babel-execute:ts 'org-babel-execute:typescript)

(org-fancy-priorities-mode 1)

(defun org-inline-code-pad ()
  "Add left/right padding to inline ~code~ and =verbatim=."
  ;; This function runs from `after-change-functions'.  Preserve match data:
  ;; commands such as `org-todo' may still be using a match they established
  ;; before making the change that invoked this hook.
  (save-match-data
    (remove-overlays (point-min) (point-max) 'org-inline-pad t)
    (save-excursion
      (goto-char (point-min))
      ;; `org-verbatim-re' only matches real spans: matching delimiters,
      ;; valid border chars, and no whitespace just inside the markers —
      ;; unlike a naive "[=~]...[=~]" it won't fire on prose like
      ;; "false = absent; true = single-vault".  Group 2 is the span
      ;; including markers, group 4 the body.
      (while (re-search-forward org-verbatim-re nil t)
        (let ((beg  (match-beginning 2))
              (end  (match-end 2))
              (body (match-string 4)))
          ;; Same exclusions org's fontification applies: don't span
          ;; lines, and in a table row don't span cell boundaries.
          (unless (or (string-search "\n" body)
                      (and (save-excursion
                             (goto-char beg)
                             (org-match-line "[ \t]*|"))
                           (string-search "|" body)))
            (let ((ov (make-overlay beg end)))
              (overlay-put ov 'org-inline-pad t)
              (overlay-put ov 'face 'org-verbatim) ; keep your face
              ;; add 1 space “padding” on each side, colored like org-verbatim
              (overlay-put ov 'before-string
                           (propertize " " 'face '(variable-pitch org-verbatim)))
              (overlay-put ov 'after-string
                           (propertize " " 'face '(variable-pitch org-verbatim)))))
          ;; The char after a span can double as the pre-border of the
          ;; next one; the search consumed it, so back up to the span end.
          (goto-char end))))))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                              ORG-VARS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(setq
 org-confirm-babel-evaluate nil
 org-modern-checkbox '((?X . "✅") (?- . "⏺️") (?\s . "⬜"))
 org-modern-list '((?+ . "●") (?- . "⪧") (?* . "•"))
 org-ellipsis " ⤵"
 org-fold-core-style 'text-properties
 org-hide-emphasis-markers t
 org-modern-fold-stars '(("" . "") ("" . "") ("" . "") ("" . "") ("" . ""))
 org-modern-hide-stars t
 org-modern-star 'fold
 ;; valign handles table alignment; org-modern's table prettification
 ;; fights with valign's separator-row overlays (short/shifted rule line)
 org-modern-table nil
 org-pandoc-options '((wrap . "none") (metadata . "nil") (standalone . "false"))
 org-roam-directory "~/org-roam"
 org-src-tab-acts-natively  nil
 org-use-sub-superscripts '{}
 )

(defface org-bullet-reface
  '((t :foreground "#5FAFFF"))
  "Face for all org-modern list bullets.")

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                             ORG-HOOKS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

                                        ; (with-eval-after-load 'org
                                        ;  (ligature-set-ligatures 'org-mode '("->" "=>" "<=" ">=" "==" "!=" "<-")))

(add-hook 'org-mode-hook #'org-enable-hover-links)
(add-hook 'org-mode-hook #'org-modern-bullet-coloring)
(add-hook 'org-capture-mode-hook #'reset-org-capture-header-line)
(add-hook 'org-mode-hook #'setup-org-mode)
(add-hook 'org-modern-mode-hook (lambda () (font-lock-flush) (font-lock-ensure)))

(eval-after-load "org"
  '(progn
     (define-key org-mode-map (kbd "C-c b") 'org-babel-tangle-block)))

(eval-after-load "org-present"
  '(progn
     (add-hook 'org-present-mode-hook
               #'(lambda ()
                   (org-display-inline-images)
                   (evil-define-key 'normal org-present-mode-keymap
                     (kbd "<left>")  'org-present-prev
                     (kbd "<right>") 'org-present-next
                     "q"             'org-present-quit)
                   (text-scale-set 2)
                   (setq visual-fill-column-width 50)
                   (funcall #'(lambda ()
                                (message "setting org shift tab")
                                (org-shifttab)
                                ))
                   ))
     (add-hook 'org-present-mode-quit-hook
               #'(lambda ()
                   (org-remove-inline-images)
                   (text-scale-set 1)
                   (setq visual-fill-column-width 100)
                   ))))

(add-hook 'org-mode-hook
          (lambda ()
            (org-inline-code-pad)
            ;; refresh padding when editing
            (add-hook 'after-change-functions
                      (lambda (&rest _) (when (derived-mode-p 'org-mode)
                                          (org-inline-code-pad)))
                      nil t)))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                            ORG-BINDINGS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(spacemacs/set-leader-keys-for-major-mode 'org-mode "bC" 'org-babel-copy-src-body)

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                             ORG-AGENDA
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(setq
 org-agenda-block-separator ?─
 org-agenda-custom-commands
 '(("v" "A better agenda view"

    (;; Priority sections
     (tags-todo "PRIORITY=\"A\""
                ((org-agenda-skip-function
                  '(org-agenda-skip-entry-if 'todo 'done))
                 (org-agenda-overriding-header
                  "High-priority unfinished tasks:")))

     (tags-todo "PRIORITY=\"B\""
                ((org-agenda-skip-function
                  '(org-agenda-skip-entry-if 'todo 'done))
                 (org-agenda-overriding-header
                  "Medium-priority unfinished tasks:")))

     (tags-todo "PRIORITY=\"C\""
                ((org-agenda-skip-function
                  '(org-agenda-skip-entry-if 'todo 'done))
                 (org-agenda-overriding-header
                  "Low-priority unfinished tasks:")))

     ;; Daily agenda with time grid
     (agenda ""
             ((org-agenda-overriding-header "Schedule")
              (org-agenda-span 1)
              (org-agenda-time-grid
               '((daily today require-timed)
                 (800 1000 1200 1400 1600 1800 2000)
                 ""
                 ""))))

     ;; Remaining TODOs
     (alltodo ""
              ((org-agenda-overriding-header "All remaining TODOs"))))))

 org-agenda-time-grid '((daily today require-timed)
                        (800 1000 1200 1400 1600 1800 2000)
                        ;; now line: leading space, no trailing
                        ""
                        ;; grid line: no leading, trailing space
                        ""
                        ))

(custom-set-faces '(org-agenda-block-separator
                    ((t (:foreground "#3A4A5A"))))) ;; pick a subtle gray/blue

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                             EVIL-MODE
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(defun evil-jump-backward-centered (&optional count)
  (interactive)
  (evil-jump-backward count)
  (evil-scroll-line-to-center count))

(defun evil-search-next-centered (&optional count)
  (interactive)
  (evil-ex-search-next)
  (evil-scroll-line-to-center count))

(defun evil-search-previous-centered (&optional count)
  (interactive)
  (evil-ex-search-previous)
  (evil-scroll-line-to-center count))

(defun evil-jump-forward-centered (&optional count)
  (interactive)
  (evil-jump-forward count)
  (evil-scroll-line-to-center count))

(defun evil-scroll-down-centered (&optional count)
  (interactive)
  (evil-scroll-down count)
  (evil-scroll-line-to-center count))

(defun evil-scroll-up-centered (&optional count)
  (interactive)
  (evil-scroll-up count)
  (evil-scroll-line-to-center count))

(with-eval-after-load 'evil
  (evil-add-command-properties 'evil-search-next :repeat 'abort)
  (evil-add-command-properties 'evil-search-previous :repeat 'abort))

(setq evil-emacs-state-cursor '("SeaGreen4" box)
      evil-normal-state-cursor '("SeaGreen4" box)
      evil-operator-state-cursor '("red" hollow)
      evil-replace-state-cursor '("red" bar)
      evil-visual-state-cursor '("cyan" box))

(define-key evil-normal-state-map (kbd "<remap> <evil-next-line>") 'evil-next-visual-line)
(define-key evil-normal-state-map (kbd "<remap> <evil-previous-line>") 'evil-previous-visual-line)
(define-key evil-motion-state-map (kbd "<remap> <evil-next-line>") 'evil-next-visual-line)
(define-key evil-motion-state-map (kbd "<remap> <evil-previous-line>") 'evil-previous-visual-line)
(define-key evil-motion-state-map (kbd "<remap> <evil-ex-search-next>") 'evil-search-next-centered )
(define-key evil-motion-state-map (kbd "<remap> <evil-ex-search-previous>") 'evil-search-previous-centered)
(define-key evil-motion-state-map (kbd "<remap> <evil-jump-backward>") 'evil-jump-backward-centered)
(define-key evil-motion-state-map (kbd "<remap> <evil-jump-forward>") 'evil-jump-forward-centered)
(define-key evil-motion-state-map (kbd "<remap> <evil-scroll-down>") 'evil-scroll-down-centered)
(define-key evil-motion-state-map (kbd "<remap> <evil-scroll-up>") 'evil-scroll-up-centered)

(defun setup-yaml-mode ()
  (spacemacs/toggle-absolute-line-numbers-on)
  (highlight-indentation-mode 1))

(defun setup-markdown-mode ()
  (pretty-print-header)
  (setq global-hl-line-mode nil)
  (markdown-toggle-markup-hiding 1)
  (markdown-indent-mode 1)
  (solaire-mode -1))

(defun kube-hook ()
  (pretty-print-header)
  (solaire-mode -1))

(defun lsp-go-install-save-hooks ()
  (add-hook 'before-save-hook #'lsp-format-buffer t t)
  (add-hook 'before-save-hook #'lsp-organize-imports t t))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                          SPACEMACS REMAPS
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(spacemacs/set-leader-keys-for-major-mode 'elm-mode "fr" 'lsp-ui-peek-find-references)
(spacemacs/set-leader-keys-for-major-mode 'elm-mode "ug" 'lsp-ui-doc-glance)
(spacemacs/set-leader-keys-for-major-mode 'elm-mode "uf" 'lsp-ui-doc-focus-frame)
(spacemacs/set-leader-keys-for-major-mode 'elm-mode "us" 'lsp-ui-doc-show)
(spacemacs/set-leader-keys-for-major-mode 'elm-mode "uh" 'lsp-ui-doc-hide)
(spacemacs/set-leader-keys-for-major-mode 'haskell-mode "fr" 'lsp-ui-peek-find-references)
(spacemacs/set-leader-keys-for-major-mode 'haskell-mode "ug" 'lsp-ui-doc-glance)
(spacemacs/set-leader-keys-for-major-mode 'haskell-mode "uf" 'lsp-ui-doc-focus-frame)
(spacemacs/set-leader-keys-for-major-mode 'haskell-mode "us" 'lsp-ui-doc-show)
(spacemacs/set-leader-keys-for-major-mode 'haskell-mode "uh" 'lsp-ui-doc-hide)
(spacemacs/set-leader-keys-for-major-mode 'haskell-mode "al" 'lsp-avy-lens)

(spacemacs/set-leader-keys-for-minor-mode 'gptel-mode "RET" 'gptel-send)

(spacemacs/set-leader-keys "gn" 'diff-hl-next-hunk)
(spacemacs/set-leader-keys "gp" 'diff-hl-previous-hunk)

(spacemacs/set-leader-keys "Fp" 'posframe-delete-all)

(add-to-list 'auto-mode-alist '("\\.js\\'" . react-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . typescript-tsx-mode))
(add-to-list 'auto-mode-alist '("\\.js\\'" . typescript-mode))
(add-to-list 'auto-mode-alist '("\\.jsx\\'" . typescript-tsx-mode))

;; Disabled 2026-09: unused for ages, and each require warned at startup
;; about missing VS Code debug adapters (dap-node-setup etc. never run).
;; They also half-die on Emacs 31 ("Invalid face box" in dap-mouse.el /
;; dap-overlays.el). Re-enable + run M-x dap-node-setup if dap debugging
;; is ever needed again.
;; (with-demoted-errors "dap require failed: %S"
;;   (require 'dap-node)
;;   (require 'dap-chrome)
;;   (require 'dap-firefox))

(remove-hook 'org-present-mode-hook 'spacemacs//org-present-start)

(defun fix-variable-pitch ()
  (solaire-mode 0)
  (pretty-print)
  (variable-pitch-mode)
  (setq-local global-hl-line-mode nil)
  )

(add-hook 'Info-mode-hook #'fix-variable-pitch)
(add-hook 'markdown-mode-hook #'setup-markdown-mode)
(add-hook 'help-mode-hook #'pretty-print)
(add-hook 'lsp-help-mode-hook #'pretty-print)
(add-hook 'yaml-mode-hook #'setup-yaml-mode)
(add-hook 'haskell-mode-hook 'pretty-lambdas-haskell)
(add-hook 'elm-mode-hook #'pretty-lambdas-haskell)
(add-hook 'go-mode-hook #'lsp-deferred)
(add-hook 'go-mode-hook #'lsp-go-install-save-hooks)
(add-hook 'eww-mode-hook #'pretty-print)
(add-hook 'kubernetes-overview-mode-hook 'kube-hook)
(add-hook 'js-mode-hook #'(lambda () (buffer-face-set :foreground "white")))
(add-hook 'org-modern-mode-hook #'(lambda () (variable-pitch-mode t)))

(define-derived-mode ts-mode typescript-mode "ts"
  "Major mode for editing ts code blocks.")

(setup-indent 2)
(helm-ff-icon-mode)
;; The toggle is defined inside the layer's own `do-after-display-system-init',
;; so under `emacs --daemon' it does not exist yet when user-config runs and
;; calling it here aborts the rest of this file. Defer on the same signal.
(spacemacs|do-after-display-system-init
  (spacemacs/toggle-vi-tilde-fringe-off))
(solaire-global-mode +1)
(pixel-scroll-precision-mode)
(make-variable-buffer-local 'global-hl-line-mode)
(advice-add 'ediff-quit :around #'disable-y-or-n-p)
(display-time-mode t)

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           HELM-POSFRAME
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(setq helm-posframe-poshandler 'posframe-poshandler-frame-center
      helm-posframe-width      (round (* 0.618 (frame-width)))
      helm-posframe-height     (round (* 0.618 (frame-height)))
      helm-posframe-parameters '((internal-border-width . 2)
                                 (left-fringe           . 4)
                                 (right-fringe          . 4)
                                 (undecorated           . nil)))
(with-eval-after-load 'helm-swoop
  (defun jw/helm-swoop--use-posframe-when-available (orig &rest args)
    (let* ((custom-display (and (boundp 'helm-display-function)
                                helm-display-function
                                (not (eq helm-display-function #'helm-default-display-buffer))))
           ;; helm-swoop rebinds `helm-display-function' to `helm-swoop-split-window-function'.
           ;; Preserve the configured posframe or independent-frame display.
           (helm-swoop-split-window-function
            (if custom-display
                helm-display-function
              helm-swoop-split-window-function)))
      (apply orig args)))

  (advice-add 'helm-swoop :around #'jw/helm-swoop--use-posframe-when-available)
  (advice-add 'helm-multi-swoop--exec :around #'jw/helm-swoop--use-posframe-when-available))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                        HELM-FLOATING-FRAME
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;; The completion buffer goes to a real frame (title "Helm") that the
;; window manager floats.  macOS supplies its own display function in
;; os/darwin.el to center the frame while it is still hidden.

;; ──────────────── WM float rule: Hyprland (Linux) ────────────────
;; This build is Lua-configured (`hyprctl keyword' is gone); `hyprctl
;; eval' registers the rule with the running compositor.  Registration
;; is per-compositor-lifetime: the guard resets if Emacs restarts, but
;; re-registering the same named rule is harmless.
(defvar helm-floating-frame-hyprland-rule-registered nil)

(defun helm-floating-frame-hyprland-register ()
  "Register a Hyprland float rule matching the helm frame title."
  ;; Gate on the instance signature, not `executable-find': hyprctl is
  ;; installed regardless of which compositor is running this session.
  (when (and (not helm-floating-frame-hyprland-rule-registered)
             (getenv "HYPRLAND_INSTANCE_SIGNATURE")
             (executable-find "hyprctl"))
    ;; Hyprland has no per-window animation speed (only the global
    ;; animation tree carries speed/bezier), so snappiness comes from
    ;; the style: popin from 95% hides the ~400ms scale-in and leaves
    ;; the ~170ms fade as the perceived animation.  `no_anim = true'
    ;; would make it instant.
    (when (eq 0 (call-process
                 "hyprctl" nil nil nil "eval"
                 (concat "hl.window_rule({ name = \"float-helm\", "
                         "match = { title = \"^(Helm)$\" }, "
                         "float = true, "
                         "animation = \"popin 95%\" })")))
      (setq helm-floating-frame-hyprland-rule-registered t))))

;; ──────────────── WM float rule: KWin / KDE Plasma (Linux) ────────────────
;; Stock KWin stacks rather than tiles, so the frame floats on its own;
;; what it lacks is placement -- a Wayland client cannot position
;; itself, so KWin's smart placement drops the frame wherever it likes,
;; and it lands in the taskbar and alt-tab like a normal window.  A
;; KWin script loaded over D-Bus (alive until the Plasma session ends)
;; centers each new "Helm" window and marks it as a popup.  Gated on
;; the org.kde.KWin bus name because XDG_CURRENT_DESKTOP says "KDE"
;; even under Hyprland here.
(defvar helm-floating-frame-kwin-script-registered nil)

(defconst helm-floating-frame-kwin-script "\
function helmFloatSetup(window) {
    if (!window.normalWindow || window.caption != \"Helm\") return;
    window.skipTaskbar = true;
    window.skipSwitcher = true;
    window.skipPager = true;
    /* Emacs requests an undecorated frame, but KWin decorates GTK
       Wayland clients through the server-decoration protocol anyway;
       drop the decoration here, before the centering math runs on
       the decorated size. */
    window.noBorder = true;
    var area = workspace.clientArea(KWin.PlacementArea, window);
    var g = window.frameGeometry;
    g.x = area.x + (area.width - g.width) / 2;
    g.y = area.y + (area.height - g.height) / 2;
    window.frameGeometry = g;
}
workspace.windowAdded.connect(helmFloatSetup);
")

(defun helm-floating-frame-kwin-register ()
  "Load a KWin script that centers the helm frame, once per session."
  (when (and (not helm-floating-frame-kwin-script-registered)
             (featurep 'dbusbind)
             (member "org.kde.KWin"
                     (dbus-ignore-errors (dbus-list-names :session))))
    (let ((file (expand-file-name "helm-floating-frame.kwin.js"
                                  temporary-file-directory)))
      (with-temp-file file (insert helm-floating-frame-kwin-script))
      ;; Drop a leftover copy from an earlier Emacs session first;
      ;; loading a second script under the same plugin name fails.
      (dbus-ignore-errors
        (dbus-call-method :session "org.kde.KWin" "/Scripting"
                          "org.kde.kwin.Scripting" "unloadScript"
                          "helm-floating-frame"))
      (when (dbus-ignore-errors
              (dbus-call-method :session "org.kde.KWin" "/Scripting"
                                "org.kde.kwin.Scripting" "loadScript"
                                file "helm-floating-frame")
              (dbus-call-method :session "org.kde.KWin" "/Scripting"
                                "org.kde.kwin.Scripting" "start")
              t)
        (setq helm-floating-frame-kwin-script-registered t)))))

(defvar helm-floating-frame-after-display-functions nil
  "Abnormal hook run after the helm frame is displayed.
Called with two arguments, the helm frame and the parent frame.
os/<system-type>.el adds WM-specific float/placement steps here.")

(defvar persp-init-new-frame-behaviour-override)

(defun helm-floating-frame-display (buffer &optional resume)
  "Display helm BUFFER in a floating frame ~75% of the parent frame."
  (helm-floating-frame-hyprland-register)
  (helm-floating-frame-kwin-register)
  (let ((parent (selected-frame))
        ;; keep persp-mode from stamping the perspective's saved
        ;; window configuration into the new frame
        (persp-init-new-frame-behaviour-override 'persp-ignore-wconf)
        (helm-display-buffer-width  (round (* 0.75 (frame-width))))
        (helm-display-buffer-height (round (* 0.75 (frame-height)))))
    ;; helm derives the frame position and whether the prompt goes in
    ;; the header line from point's screen position (and errors when
    ;; point is scrolled out of view).  The WM centers the frame
    ;; anyway, so feed it a fixed top-center point: prompt always on
    ;; top, parent scroll position never consulted.
    (cl-letf (((symbol-function 'window-absolute-pixel-position)
               (lambda (&optional _)
                 (cons (/ (frame-native-width parent) 2) 0))))
      (helm-display-buffer-in-own-frame buffer resume))
    (run-hook-with-args 'helm-floating-frame-after-display-functions
                        (window-frame (get-buffer-window buffer t))
                        parent)))

;; os/darwin.el is loaded first; keep its creation-time centering.
(unless (eq system-type 'darwin)
  (setq helm-display-function #'helm-floating-frame-display))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           MARKDOWN-MODE
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(defvar markdown-block-type-faces
  '(("[!success]" . 'markdown-success-face)
    ("[!warning]" . 'markdown-warning-face)
    ("[!info]" . 'markdown-info-face)
    ("[!danger]" . 'markdown-danger-face))
  "Alist mapping block types to their corresponding faces in Markdown.")

(defface markdown-success-face
  '((t (:foreground "green" :weight bold)))
  "Face for success blocks in Markdown.")

(defface markdown-warning-face
  '((t (:foreground "orange" :weight bold)))
  "Face for warning blocks in Markdown.")

(defface markdown-info-face
  '((t (:foreground "blue" :weight bold)))
  "Face for info blocks in Markdown.")

(defface markdown-danger-face
  '((t (:foreground "red" :weight bold)))
  "Face for danger blocks in Markdown.")

(defun set-markdown-block-faces ()
  (interactive)
  "Set custom faces for block types in Markdown."
  (font-lock-add-keywords
   nil
   (mapcar (lambda (entry)
             (let ((block-type (car entry))
                   (face (cdr entry)))
               (cons (format "^> \[%s\].*" (regexp-quote block-type))
                     `(0 ',face t))))
           markdown-block-type-faces)))

(add-hook 'markdown-mode-hook 'set-markdown-block-faces)


;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                               DIRED
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(defun dired-hide-details-customization ()
  "Customize `dired-hide-details-mode` to hide timestamps, file sizes, and hard links while preserving permissions, user, and group."
  ;; Use `ls` switches to customize the output
  (setq-local dired-listing-switches "-l --group-directories-first --time-style=long-iso")
  ;; Hide details explicitly (e.g., timestamps and file sizes)
  (setq-local dired-hide-details-hide-symlink-targets nil))

(add-hook 'dired-mode-hook
          (lambda ()
            (dired-hide-details-mode 1) ; Enable hide details by default
            (dired-hide-details-customization)))

;; (setq dired-hide-details-preserved-columns '(1 2 3 4))
(setq dired-hide-details-preserved-columns nil)

(defvar dired-vlc-media-extensions
  '("mp3" "flac" "ogg" "oga" "wav" "m4a" "aac" "opus" "wma" "aiff" "ape"
    "mp4" "mkv" "avi" "webm" "mov" "flv" "wmv" "mpg" "mpeg" "m4v" "ts" "3gp" "vob")
  "File extensions that dired opens in VLC instead of Emacs.")

(defun vlc-mpeg-ts-file-p (file)
  "Return non-nil if FILE's bytes are an MPEG transport stream.
TypeScript shares the .ts extension; a transport stream is
packetized into 188-byte cells that each begin with the sync byte
0x47, so check the first three packet boundaries."
  (ignore-errors
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file nil 0 377)
      (and (> (buffer-size) 376)
           (eq (char-after 1) #x47)
           (eq (char-after 189) #x47)
           (eq (char-after 377) #x47)))))

(defun vlc-media-file-p (file)
  "Return non-nil if FILE is an audio/video file VLC should handle."
  (and (stringp file)
       (file-regular-p file)
       (let ((ext (downcase (or (file-name-extension file) ""))))
         (and (member ext dired-vlc-media-extensions)
              ;; .ts is also TypeScript — only bytes decide.
              (or (not (equal ext "ts"))
                  (vlc-mpeg-ts-file-p file))))))

(defun vlc-open-file (file)
  "Launch VLC on FILE without tying it to Emacs."
  (let ((process (start-process "vlc" nil "vlc" file)))
    (set-process-query-on-exit-flag process nil)
    (message "Opened in VLC: %s" (file-name-nondirectory file))))

(defun dired-find-file-or-vlc ()
  "Open the file at point in VLC if it is audio/video, otherwise visit it."
  (interactive)
  (let ((file (dired-get-file-for-visit)))
    (if (vlc-media-file-p file)
        (vlc-open-file file)
      (dired-find-file))))

;; Dired's RET is covered above, but helm/recentf/`SPC f f' all reach media
;; files through `find-file' instead, which visits them as raw bytes.
;; Redirect those to VLC too; `find-file-literally' remains the escape
;; hatch for genuinely inspecting a media file inside Emacs.
(defun find-file-redirect-to-vlc (orig filename &rest args)
  "Send audio/video FILENAME to VLC; visit everything else with ORIG."
  (if (vlc-media-file-p filename)
      (vlc-open-file filename)
    (apply orig filename args)))

(advice-add 'find-file :around #'find-file-redirect-to-vlc)

;; evil-collection binds RET in dired's normal-state auxiliary map, which
;; outranks `dired-mode-map', so bind buffer-locally per state instead.
(defun dired-vlc-local-keys ()
  "Bind RET to `dired-find-file-or-vlc' across evil states, buffer-locally."
  (when (fboundp 'evil-local-set-key)
    (dolist (state '(normal evilified motion))
      (evil-local-set-key state (kbd "RET") #'dired-find-file-or-vlc))))
(add-hook 'dired-mode-hook #'dired-vlc-local-keys)

(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "RET") #'dired-find-file-or-vlc))

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                               DOCKER
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(with-eval-after-load 'docker-container
  ;; Spacemacs-style major-mode leader bindings
  (spacemacs/set-leader-keys-for-major-mode 'docker-container-mode
    "h" 'docker-container-help
    "t" 'docker-container-vterm-selection
    "r" 'docker-container-restart
    "s" 'docker-container-stop
    "l" 'docker-containers)

  ;; Optional: M-/ as quick help (works under Evil too)
  (with-eval-after-load 'evil
    (evil-define-key 'normal docker-container-mode-map
      (kbd "M-/") 'docker-container-help)))

(setq org-html-checkbox-type 'html)

(setq org-html-checkbox-type 'html)
(setq org-html-checkbox-type 'html)

(setq docker-container-columns
      '((:name "Names" :width 50 :template "{{ json .Names }}" :sort nil :format nil)
        (:name "Id" :width 16 :template "{{ json .ID }}" :sort nil :format nil)
        (:name "Image" :width 15 :template "{{ json .Image }}" :sort nil :format nil)
        (:name "Command" :width 30 :template "{{ json .Command }}" :sort nil :format nil)
        (:name "Created" :width 23 :template "{{ json .CreatedAt }}" :sort nil
               :format (lambda (x)
                         (format-time-string "%F %T" (date-to-time x))))
        (:name "Status" :width 20 :template "{{ json .Status }}" :sort nil :format nil)
        (:name "Ports" :width 10 :template "{{ json .Ports }}" :sort nil :format nil)))


(setq vterm-always-compile-module t)

(with-eval-after-load 'vterm
  (spacemacs/user-vterm-evil-keys))

(with-eval-after-load 'evil
  (with-eval-after-load 'vterm
    (spacemacs/user-vterm-evil-keys)))

(add-hook 'vterm-mode-hook #'spacemacs/user-vterm-evil-keys)

(defun reload-term ()
  "Compile vterm, then reinstall vterm and multi-vterm packages."
  (interactive)
  ;; Step 1: Compile vterm module
  ;; Step 2: Reinstall Lisp packages
  (package-reinstall 'vterm)
  (package-reinstall 'multi-vterm)
  (message "vterm compiled and packages reinstalled."))

;; Run it once after Spacemacs has fully loaded
(spacemacs/set-leader-keys "or" #'reload-term)


(remove-hook 'org-mode-hook 'org-superstar-mode)

(setq org-html-postamble nil)
(setq org-html-with-author nil)
(setq org-html-with-date nil)

(defun fix-shades-of-purple-region-face (theme &rest _)
  "Dull down Evil visual selection highlight when using doom-shades-of-purple."
  (when (eq theme 'doom-shades-of-purple)
    (set-face-attribute 'region nil :background "#3b2f4a" :foreground nil)
    (set-face-attribute 'match nil :background "#35618a" :foreground "#ffffff" :weight 'semi-bold)
    ))

(advice-add 'load-theme :after #'fix-shades-of-purple-region-face)

;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           MINI-POSFRAME
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(mini-posframe-mode 1)

(spacemacs/declare-prefix "om" "mini-posframe")

(setq mini-posframe-width 140)

(spacemacs/set-leader-keys
  "omr" #'mini-posframe-resize
  "oms" #'mini-posframe-select-position

  ;; Top row
  "omq" #'mini-posframe-top-left
  "ome" #'mini-posframe-top-center
  "omt" #'mini-posframe-top-right

  ;; Middle row
  "oma" #'mini-posframe-center-left
  "omd" #'mini-posframe-center
  "omg" #'mini-posframe-center-right

  ;; Bottom row
  "omz" #'mini-posframe-bottom-left
  "omc" #'mini-posframe-bottom-center
  "omb" #'mini-posframe-bottom-right
  )

;; --- emacs-lsp-booster integration ---

;; (defun lsp-booster--advice-json-parse (old-fn &rest args)
;;   "Parse LSP booster bytecode if present, otherwise use regular JSON parser."
;;   (or (when (equal (following-char) ?#)
;;         (let ((bc (read (current-buffer))))
;;           (when (byte-code-function-p bc)
;;             (funcall bc))))
;;       (apply old-fn args)))

;; (advice-add (if (fboundp 'json-parse-buffer)
;;                 'json-parse-buffer
;;               'json-read)
;;             :around #'lsp-booster--advice-json-parse)


;; (defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
;;   "Wrap LSP server command with emacs-lsp-booster if available."
;;   (let ((orig (funcall old-fn cmd test?)))
;;     (if (and (not test?)
;;              (executable-find "emacs-lsp-booster"))
;;         (cons "emacs-lsp-booster" orig)
;;       orig)))

;; (advice-add 'lsp-resolve-final-command :around #'lsp-booster--advice-final-command)


;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
;;                           PDF VIEW MODE
;; ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

(defun update-pdf-view-midnight-colors ()
  "Set `pdf-view-midnight-colors` to match the current theme background.
If `solaire-default-face` is available, use its background; otherwise use the default face."
  (let* ((default-fg (face-foreground 'default nil t))
         (default-bg (face-background 'default nil t))
         (solaire-bg (when (facep 'solaire-default-face)
                       (face-background 'solaire-default-face nil t)))
         (chosen-bg (or solaire-bg default-bg)))
    (setq pdf-view-midnight-colors (cons default-fg chosen-bg))
    (message "pdf-view-midnight-colors set to: %s" pdf-view-midnight-colors)))

(update-pdf-view-midnight-colors)

(advice-add 'load-theme :after (lambda (&rest _) (update-pdf-view-midnight-colors)))

(add-hook 'pdf-view-mode-hook
          (lambda ()
            (set-window-scroll-bars (selected-window) nil nil)
            (setq vertical-scroll-bar nil)))

(defun disable-large-file-warning-for-pdf (orig-fun filename &rest args)
  "Skip large file warning for PDFs, otherwise use ORIG-FUN normally."
  (let ((large-file-warning-threshold
         (if (string-match-p "\\.pdf\\'" filename)
             nil
           large-file-warning-threshold)))
    (apply orig-fun filename args)))

(advice-add 'find-file-noselect :around #'disable-large-file-warning-for-pdf)

(with-eval-after-load 'org-modern
  (defface org-modern-in-progress
    '((t (:inherit org-modern-label)))
    "Face for the IN PROGRESS status label."
    :group 'org-modern)
  ;; All status labels and progress cookies share the same typography.
  ;; Keep state-specific differences to their colors and border colors.
  (custom-set-faces
   `(org-modern-label
     ((t (:family "Helvetica"
                  :height ,(face-attribute 'default :height nil 'default) :width normal :weight bold :underline nil
                  :box (:line-width 1 :color "#07273B")))))
   '(org-modern-todo
     ((t (:inherit org-modern-label
                   :foreground "#D77070" :background "#3A2020"
                   :inverse-video nil
                   :box (:line-width 1 :color "#D77070")))))
   '(org-modern-done
     ((t (:inherit org-modern-label
                   :foreground "#5FAF5F" :background "#1F3A1F"
                   :box (:line-width 1 :color "#5FAF5F")))))
   ;; Progress segments use the status colors and typography, without
   ;; drawing a separate status-label border around each segment.
   '(org-modern-progress-complete
     ((t (:inherit org-modern-done :box nil))))
   '(org-modern-progress-incomplete
     ((t (:inherit org-modern-todo :box nil))))
   '(org-modern-in-progress
     ((t (:inherit org-modern-label
                   :foreground "#D4AA00" :background "#3A2F00"
                   :box (:line-width 1 :color "#D4AA00")))))
   '(org-modern-priority
     ((t (:inherit default))))
   '(org-modern-tag
     ((t (:family "Helvetica" :weight semibold :height 0.9
                  :foreground "#33878F" :background "#0D2224"
                  :box (:line-width 1 :color "#33878F")))))
   '(org-special-keyword ((t (:inherit org-headline-done)))))
  ;; This is a variable containing keyword overrides, not a face.
  (setf (alist-get "IN PROGRESS" org-modern-todo-faces nil nil #'equal)
        'org-modern-in-progress))

;; Emacs stretches a face's :box and :background over the whole screen
;; row, so the default-height status labels sink to the baseline of
;; the scaled headings, leaving a tall empty box above the keyword.
;; The row cannot shrink around the label — the heading text
;; legitimately sets its height — so instead the label text scales up
;; to its heading's height and fills the box, which also centers it.
(defun org-modern-heading-label-matcher (limit)
  "Match a heading's todo keyword before LIMIT."
  (and org-todo-regexp
       (re-search-forward
        (concat "^\\(\\*+\\)[ \t]+\\(" org-todo-regexp "\\)\\(?:[ \t]\\|$\\)")
        limit t)))

(defun org-modern-heading-label-height ()
  "Face plist scaling the matched todo label to its heading's height."
  (let* ((level (- (match-end 1) (match-beginning 1)))
         (face (if org-cycle-level-faces
                   (nth (% (1- level) org-n-level-faces) org-level-faces)
                 (nth (1- (min level org-n-level-faces)) org-level-faces)))
         (height (face-attribute face :height nil 'default)))
    (list :height (if (integerp height)
                      (/ (float height)
                         (face-attribute 'default :height nil 'default))
                    height))))

(defun org-modern-scale-heading-labels ()
  "Scale todo labels to their headings' heights.
Added on `org-modern-mode-hook' so the keyword lands after
org-modern's own, whose fontifier replaces the label face
outright; prepending over its result keeps the chip colors."
  (font-lock-add-keywords
   nil
   '((org-modern-heading-label-matcher
      (2 (org-modern-heading-label-height) prepend)))
   'append))

(add-hook 'org-modern-mode-hook #'org-modern-scale-heading-labels)

(defvar org-modern-debug nil
  "When non-nil, log org-modern face fallback decisions at startup.")

(defun org-modern-log (fmt &rest args)
  "Log FMT with ARGS when `org-modern-debug' is non-nil."
  (when org-modern-debug
    (apply #'message (concat "[org-modern debug] " fmt) args)))

(with-eval-after-load 'org

  (defun face-defined-by-theme-or-user-p (face)
    (let* ((theme-spec  (face-spec-set face nil 'theme))
           (custom-spec (face-spec-set face nil 'custom)))
      (org-modern-log "%s: theme=%S custom=%S"
                      face theme-spec custom-spec)
      (or theme-spec custom-spec)))

  (org-modern-log "--- Checking org-modern date/time fallback logic ---")

  (unless (face-defined-by-theme-or-user-p 'org-modern-date-active)
    (org-modern-log "Applying fallback: org-modern-date-active")
    (custom-set-faces
     '(org-modern-date-active
       ((t (:foreground "#1696c1" :background "#163244"))))))

  (unless (face-defined-by-theme-or-user-p 'org-modern-date-inactive)
    (org-modern-log "Applying fallback: org-modern-date-inactive")
    (custom-set-faces
     '(org-modern-date-inactive
       ((t (:foreground "#106e8d" :background "#162736"))))))

  (unless (face-defined-by-theme-or-user-p 'org-modern-time-active)
    (org-modern-log "Applying fallback: org-modern-time-active")
    (custom-set-faces
     '(org-modern-time-active
       ((t (:foreground "#1696c1" :background "#163244"))))))

  (unless (face-defined-by-theme-or-user-p 'org-modern-time-inactive)
    (org-modern-log "Applying fallback: org-modern-time-inactive")
    (custom-set-faces
     '(org-modern-time-inactive
       ((t (:foreground "#106e8d" :background "#162736")))))))

(advice-add 'groovy-mode :after (lambda (&rest _) (tree-sitter-hl-mode -1)))

(spacemacs/set-leader-keys "op" 'yank-media)

(defun remove-mmd-header-ids ()
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward " \\[[a-z0-9-]+\\]$" nil t)
      (replace-match ""))))
;; Use after export:
;; (add-hook 'org-export-filter-final-output-functions #'remove-mmd-header-ids);; 1) Major/minor mode hook: 0-arg lambda
(with-eval-after-load 'lsp-ui-doc
  ;; 1) Major/minor mode hook: 0-arg lambda
  (add-hook 'lsp-ui-doc-mode-hook
            (lambda ()
              ;; ensure face is set (optional if theme already does it)
              (set-face-background 'lsp-ui-doc-background "#060013")
              (when-let* ((frame (lsp-ui-doc--get-frame)))
                (set-frame-parameter
                 frame 'background-color
                 (face-background 'lsp-ui-doc-background frame t)))))

  ;; 2) Frame *buffer* mode hook: also 0-arg lambda
  (add-hook 'lsp-ui-doc-frame-mode-hook
            (lambda ()
              (when-let* ((frame (lsp-ui-doc--get-frame)))
                (set-frame-parameter
                 frame 'background-color
                 (face-background 'lsp-ui-doc-background frame t)))))

  ;; 3) Child-frame creation hook: 2-arg lambda (frame window)
  (add-hook 'lsp-ui-doc-frame-hook
            (lambda (frame _window)
              ;; ensure face is set on that frame (optional)
              (set-face-background 'lsp-ui-doc-background "#060013" frame)
              ;; make the child frame background match the face
              (set-frame-parameter
               frame 'background-color
               (face-background 'lsp-ui-doc-background frame t)))))

(defun vfc-increase ()
  (interactive)
  (setq visual-fill-column-width (+ visual-fill-column-width 5))
  (when (bound-and-true-p visual-fill-column-mode)
    (visual-fill-column-adjust)))

(defun vfc-decrease ()
  (interactive)
  (setq visual-fill-column-width (max 20 (- visual-fill-column-width 5)))
  (when (bound-and-true-p visual-fill-column-mode)
    (visual-fill-column-adjust)))

(defhydra visual-fill-column-transient ()
  "Visual Fill Column"
  ("[" vfc-decrease "decrease")
  ("]" vfc-increase "increase")
  ("q" nil "quit"))

(setq org-enforce-todo-dependencies t)
(setq org-hierarchical-todo-statistics nil)

(defun org-summary-todo (n-done n-not-done)
  (let (org-log-done org-todo-log-states)
    (org-todo
     (cond
      ((= n-not-done 0) "DONE")
      ((= n-done 0) "TODO")
      (t "IN PROGRESS")))))

(add-hook 'org-after-todo-statistics-hook #'org-summary-todo)

(with-eval-after-load 'helm-projectile
  (defun helm-projectile--files-display-real (files root)
    "Create (DISPLAY . REAL) pairs with FILES and ROOT."
    (cl-loop for file in files
             for real = (expand-file-name file root)
             for file-res = (helm-ff-filter-candidate-one-by-one real t t)
             for display = (car file-res)
             collect (cons display real))))


;; Work around evil-collection-vterm.elc from 20260626 missing its provide.
(defvar evil-collection-vterm-maps '(vterm-mode-map))
(defun spacemacs/user-vterm-send-c-c ()
  "Send C-c to the process running in the current vterm."
  (interactive)
  (when (fboundp 'vterm-send-key)
    (vterm-send-key "c" nil nil t)))
(defun spacemacs/user-vterm-send-c-d ()
  "Send C-d to the process running in the current vterm."
  (interactive)
  (when (fboundp 'vterm-send-key)
    (vterm-send-key "d" nil nil t)))
(defun spacemacs/user-vterm-evil-keys ()
  "Repair terminal control keys in vterm under Evil."
  (when (boundp 'vterm-mode-map)
    (define-key vterm-mode-map (kbd "C-d") #'spacemacs/user-vterm-send-c-d)
    (when (fboundp 'evil-define-key)
      (evil-define-key 'insert vterm-mode-map
        (kbd "C-c") #'spacemacs/user-vterm-send-c-c
        (kbd "C-d") #'spacemacs/user-vterm-send-c-d))))
(defun spacemacs/user-vterm-evil-collection-setup ()
  "Minimal vterm setup while the packaged evil-collection vterm file is broken."
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state 'vterm-mode 'insert))
  (spacemacs/user-vterm-evil-keys))
(defalias 'evil-collection-vterm-setup
  #'spacemacs/user-vterm-evil-collection-setup)
(with-eval-after-load 'evil-collection
  (defalias 'evil-collection-vterm-setup
    #'spacemacs/user-vterm-evil-collection-setup)
  (provide 'evil-collection-vterm))
(provide 'evil-collection-vterm)

(spacemacs/set-leader-keys ":" #'eval-expression)

;; Hunspell's en_US.aff declares WORDCHARS as digits plus the curly
;; apostrophe only, and ispell.el builds its word tokenizer from that
;; line -- so "isn't" gets split into "isn" and "t" and each side is
;; spell-checked alone.  Overriding the dictionary entry here (the
;; -local- alist takes precedence over the .aff autodetection) puts
;; both apostrophes back inside words.
(with-eval-after-load 'ispell
  (setq ispell-local-dictionary-alist
        '(("en_US" "[[:alpha:]]" "[^[:alpha:]]" "['’]" t
           ("-d" "en_US") nil utf-8))
        ispell-local-dictionary "en_US"))

(setq zoho-desk-signature-html
      (concat
       "<div title=\"sign_holder::start\"></div>"
       "<div style=\"font-family: Arial, Helvetica, sans-serif\">"
       "<p style=\"font-size: 13.33px\">Best regards,&nbsp;</p>"
       "<table style=\"width: 243pt; max-width: 100%; border-width: 1.5pt 0 0;"
       " border-style: solid none none\""
       " cellpadding=\"0\" cellspacing=\"0\" border=\"0\"><tbody><tr>"
       "<td style=\"vertical-align: top; width: 91.5pt;"
       " padding: 7.5pt 0.75pt 0.75pt\">"
       "<a href=\"https://iqnox.com/\" target=\"_blank\">"
       "<img src=\"file://"
       (expand-file-name
        "layers/zoho-tickets/local/zoho-desk/zoho-desk-signature-logo.png"
        dotspacemacs-directory)
       "\"></a></td>"
       "<td style=\"vertical-align: top; width: 147pt;"
       " padding: 7.5pt 0.75pt 0.75pt 15pt\">"
       "<p style=\"margin: 0; line-height: 18pt\">"
       "<b style=\"font-size: 13.5pt; color: #192e58\">Joshua Wood</b><br>"
       "<span style=\"font-size: 9pt; color: #192e58\">"
       "Senior Solutions Engineer</span></p>"
       "<p style=\"margin: 0; line-height: 18pt; font-size: 10pt\">"
       "<a href=\"mailto:josh.wood@iqnox.com\">josh.wood@iqnox.com</a></p>"
       "</td></tr></tbody></table></div>"
       "<div title=\"sign_holder::end\"></div>"))

;; Org -> pdf-tools: make `[[file:manual.pdf::413]]' land on page 413.
;; Org's built-in handler (ol-docview.el) calls `doc-view-goto-page', which is
;; inert in `pdf-view-mode', so a page-qualified link would open the file at
;; page 1.  An `org-file-apps' entry whose cdr is a function is invoked as
;; (funcall cmd file link) with the search option still attached to LINK, so
;; the page can be recovered there.  `org-open-file' with in-emacs = 1 forces
;; the plain Emacs path, so this does not recurse back into this handler.
;; `org-file-apps' is a defcustom in org.el, so it is void until org loads.
;; org-babel-do-load-languages above happens to load org before this point,
;; but a bare add-to-list here would signal void-variable and abort the rest
;; of this file if that ever stopped being true -- hence the eval-after-load.
(with-eval-after-load 'org
  (add-to-list 'org-file-apps
               '("\\.pdf\\'" . (lambda (file link)
                                 (let ((page (and (string-match "::\\([0-9]+\\)" link)
                                                  (string-to-number (match-string 1 link)))))
                                   (org-open-file file 1)
                                   (when page
                                     (cond ((derived-mode-p 'pdf-view-mode) (pdf-view-goto-page page))
                                           ((derived-mode-p 'doc-view-mode) (doc-view-goto-page page)))))))))

;; Expose a named socket in GUI sessions so they can be inspected with
;; `emacsclient -s gui' (the plain "server" socket belongs to the daemon).
;; Sitting at the end of config.el, a live socket also proves the whole
;; file loaded without an error aborting it partway.
(unless (daemonp)
  (require 'server)
  (setq server-name "gui")
  (unless (server-running-p)
    (server-start)))
