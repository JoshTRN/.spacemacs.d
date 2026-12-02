;; -*- lexical-binding: t -*-

;;; packages.el --- kotlin-lsp layer packages file for Spacemacs

(defconst kotlin-lsp-packages
  '(lsp-mode)
  "The list of Lisp packages required by the kotlin-lsp layer.")

(defun kotlin-lsp/post-init-lsp-mode ()
  (with-eval-after-load 'lsp-mode
    (add-to-list 'lsp-disabled-clients 'kotlin-ls)
    (lsp-register-client
     (make-lsp-client
      :new-connection (lsp-stdio-connection
                       (lambda () (list kotlin-lsp-server-executable "--stdio")))
      :major-modes '(kotlin-mode kotlin-ts-mode)
      :priority 1
      :uri-handlers (lsp-ht ("jar" #'kotlin-lsp--uri-handler)
                            ("jrt" #'kotlin-lsp--uri-handler))
      :server-id 'kotlin-lsp))))
