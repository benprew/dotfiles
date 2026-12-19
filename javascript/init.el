;;; -*- lexical-binding: t; -*-

;; Add each trusted project directory to `trusted-content' to enable its tools.

(setq js-indent-level 2)

(use-package web-mode
  :ensure t
  :mode ("\\.phtml\\'" "\\.tpl\\.php\\'" "\\.blade\\.php\\'"
         "\\.jsp\\'"  "\\.as[cp]x\\'"  "\\.erb\\'"  "\\.html?\\'"
         "/\\(views\\|html\\|theme\\|templates\\)/.*\\.php\\'" "\\.tmpl\\'")
  :config  (setq web-mode-markup-indent-offset 2)
  (setq web-mode-css-indent-offset 2)
  (setq web-mode-code-indent-offset 2)
  (setq web-mode-disable-autocompletion t)
  (setq web-mode-engines-alist
        '(("go"    . "\\.tmpl\\'"))))

(treesit-add-language-source 'html "https://github.com/tree-sitter/tree-sitter-html")
(treesit-add-language-source 'javascript "https://github.com/tree-sitter/tree-sitter-javascript")
(treesit-add-language-source 'typescript "https://github.com/tree-sitter/tree-sitter-typescript"
                             "master" "typescript/src")
(treesit-add-language-source 'tsx "https://github.com/tree-sitter/tree-sitter-typescript"
                             "master" "tsx/src")

(add-to-list 'auto-mode-alist '("\\.[cm]js\\'" . js-mode))
(add-to-list 'auto-mode-alist
             (cons "\\.[cm]ts\\'" (if (fboundp 'typescript-ts-mode-maybe)
                                      'typescript-ts-mode-maybe
                                    'typescript-ts-mode)))

;; Emacs uses both names for JavaScript files.
(when (treesit-language-available-p 'javascript)
  (add-to-list 'major-mode-remap-alist '(js-mode . js-ts-mode))
  (add-to-list 'major-mode-remap-alist '(javascript-mode . js-ts-mode)))

;; Use the fallback server from javascript/install.sh in GUI frames.
(add-to-list 'exec-path (expand-file-name "~/.local/bin") t)

(defun btp/js-tool (name)
  "Return (ROOT . PROGRAM) for the nearest copy of NAME in a trusted buffer."
  (when-let* (buffer-file-name
              ((trusted-content-p))
              (path (concat "node_modules/.bin/" name))
              (root (locate-dominating-file default-directory path))
              (program (expand-file-name path root))
              ((file-executable-p program)))
    (cons (expand-file-name root) program)))

(defun btp/js-eglot-contact (&optional interactive _project)
  "Use the project compiler as the language server for TypeScript 7 or later."
  (if-let* ((tsc (cdr (btp/js-tool "tsc")))
            (version (ignore-errors (car (process-lines tsc "--version"))))
            ((string-match "Version \\([0-9]+\\)\\." version))
            ((>= (string-to-number (match-string 1 version)) 7)))
      (list tsc "--lsp" "--stdio")
    (funcall (eglot-alternatives '(("typescript-language-server" "--stdio")))
             interactive)))

(use-package eglot
  :ensure nil
  :config
  (add-to-list 'eglot-server-programs
               '(((js-mode :language-id "javascript")
                  (js-ts-mode :language-id "javascript")
                  (tsx-ts-mode :language-id "typescriptreact")
                  (typescript-ts-mode :language-id "typescript"))
                 . btp/js-eglot-contact)))

(use-package flymake-collection-eslint
  :ensure flymake-collection
  :commands flymake-collection-eslint)

(defun btp/js-eslint (report-fn &rest args)
  "Run the Flymake checker with the project copy of ESLint."
  (if-let* ((tool (btp/js-tool "eslint")))
      (let ((default-directory (car tool))
            (exec-path (list (file-name-directory (cdr tool)))))
        (apply #'flymake-collection-eslint report-fn args))
    (funcall report-fn nil)))

(use-package reformatter
  :ensure t
  :config
  (reformatter-define prettier
    :program (or (cdr (btp/js-tool "prettier"))
                 (user-error "No trusted project copy of Prettier"))
    :args (list "--stdin-filepath" buffer-file-name)
    :mode nil))

(defvar-local btp/js-prettier-on-save t
  "Set this to nil in .dir-locals.el to disable Prettier on save.")
(put 'btp/js-prettier-on-save 'safe-local-variable #'booleanp)

(defun btp/js-prettier-before-save ()
  "Format the complete file from the directory that contains the ignore files."
  (when-let* (btp/js-prettier-on-save
              (default-directory (car (btp/js-tool "prettier"))))
    (save-restriction
      (widen)
      (prettier-buffer))))

(defun btp/js-setup ()
  "Enable the project tools only for trusted JavaScript and TypeScript files."
  (when (and (memq major-mode '(js-mode js-ts-mode typescript-ts-mode tsx-ts-mode))
             (trusted-content-p))
    (eglot-ensure)
    (add-hook 'before-save-hook #'btp/js-prettier-before-save nil t)
    (when (btp/js-tool "eslint")
      ;; Eglot replaces the list of Flymake backends when it starts.
      (let ((enable (lambda ()
                      (add-hook 'flymake-diagnostic-functions #'btp/js-eslint nil t))))
        (funcall enable)
        (add-hook 'eglot-managed-mode-hook enable nil t)))))

(add-hook 'js-base-mode-hook #'btp/js-setup)
(add-hook 'typescript-ts-base-mode-hook #'btp/js-setup)
