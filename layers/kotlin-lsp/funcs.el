;; -*- lexical-binding: t -*-

;;; funcs.el --- kotlin-lsp layer functions file for Spacemacs

(defun kotlin-lsp--uri-handler (uri)
  "Materialize a jar:/jrt: URI as a cached file of decompiled source."
  (let* ((entry (file-name-nondirectory (car (last (split-string uri "!/")))))
         (name (if (string-suffix-p ".class" entry)
                   (concat (file-name-sans-extension entry) ".java")
                 entry))
         (dir (expand-file-name (md5 uri)
                                (expand-file-name "kotlin-lsp-decompiled"
                                                  (temporary-file-directory))))
         (path (expand-file-name name dir)))
    (unless (file-exists-p path)
      (let ((text (lsp-get (lsp-request "workspace/textDocumentContent"
                                        (list :uri uri))
                           :text)))
        (make-directory dir t)
        (write-region text nil path nil 'silent)))
    path))
