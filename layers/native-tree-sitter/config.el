;; -*- lexical-binding: t -*-

(defvar native-tree-sitter-remap-alist
  '((python-mode . python-ts-mode)
    (typescript-mode . typescript-ts-mode)
    (typescript-tsx-mode . tsx-ts-mode)
    (js2-mode . js-ts-mode)
    (js-mode . js-ts-mode))
  "Base major modes remapped to built-in tree-sitter modes.")

(defvar native-tree-sitter-bridge-alist
  '((python-ts-mode . python-mode)
    (typescript-ts-mode . typescript-mode)
    (tsx-ts-mode . typescript-tsx-mode)
    (js-ts-mode . js2-mode))
  "Ts modes inheriting leader keys and hooks from a base mode.")

(defvar native-tree-sitter-excluded-hook-functions
  '(js2-imenu-extras-mode)
  "Base mode hook functions not run in ts-mode buffers.")

(defvar native-tree-sitter-font-lock-level 4
  "Value for `treesit-font-lock-level'.")

(with-eval-after-load 'bind-map
  (native-tree-sitter/setup))
