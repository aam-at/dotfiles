;; -*- lexical-binding: t; -*-
;; Shared C, C++ and CUDA language-server setup.

(add-to-list 'auto-mode-alist '("\\.\\(cu\\|cuh\\)\\'" . c++-mode))

(defun aam/cpp-setup ()
  "Configure clangd for C, C++ and CUDA buffers."
  (when (aam/eglot-client-p)
    (with-eval-after-load 'eglot
      (add-to-list 'eglot-server-programs
                   '((c-mode c++-mode c++-ts-mode)
                     . ("clangd" "--background-index")))))
  (when (aam/lsp-client-p)
    (with-eval-after-load 'lsp-clangd
      (setq lsp-clients-clangd-args '("--background-index")))))

(provide 'config-cpp)
