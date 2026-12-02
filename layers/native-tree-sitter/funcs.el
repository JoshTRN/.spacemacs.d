;; -*- lexical-binding: t -*-

(defun native-tree-sitter//run-base-hook (hook)
  (dolist (fn (and (boundp hook) (symbol-value hook)))
    (unless (or (eq fn t)
                (memq fn native-tree-sitter-excluded-hook-functions))
      (funcall fn))))

(defun native-tree-sitter//bridge (ts-mode base-mode)
  (spacemacs/inherit-leader-keys-from-parent-mode ts-mode base-mode)
  (let ((base-hook (intern (format "%s-hook" base-mode)))
        (base-local-vars-hook (intern (format "%s-local-vars-hook" base-mode))))
    (add-hook (intern (format "%s-hook" ts-mode))
              (lambda () (native-tree-sitter//run-base-hook base-hook)))
    (add-hook (intern (format "%s-local-vars-hook" ts-mode))
              (lambda () (native-tree-sitter//run-base-hook base-local-vars-hook)))))

(defun native-tree-sitter/setup ()
  (setq treesit-font-lock-level native-tree-sitter-font-lock-level
        treesit-auto-install-grammar 'always)
  (dolist (pair native-tree-sitter-remap-alist)
    (add-to-list 'major-mode-remap-alist pair))
  (dolist (pair native-tree-sitter-bridge-alist)
    (native-tree-sitter//bridge (car pair) (cdr pair))))
