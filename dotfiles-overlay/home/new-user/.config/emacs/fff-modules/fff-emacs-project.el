;;; fff-emacs-project.el --- project management and search -*- lexical-binding: t; -*-

;;; Commentary:

;; Extracted from init.el.  Loaded via `fff-require' in init.el, so an
;; error in this file is reported but does not stop the rest of init.

;;; Code:

;;; Project / Search

(use-package project
  :ensure nil
  :defer t
  :config
  ;; Add custom project root markers
  ;; project.el looks for .git by default, but we can add more markers
  (setq project-vc-extra-root-markers
        '(".venv" "venv" "manage.py" "go.mod"
          "package.json" "Cargo.toml" "build.sh" "v.mod"
          "make.bat" "Makefile" "Dockerfile" ".editorconfig"
          ".gitignore" ".svn" ".hg" ".bzr" "Pipfile" "tox.ini"
          "requirements.txt" "pom.xml" "build.gradle"
          "Cargo.lock" "yarn.lock" "webpack.config.js"
          "Gemfile" ".ruby-version" "composer.json" ".env"
          "README.md" "README.txt" "README.org" ".eslint.js"
          "tsconfig.json" ".babelrc" ".prettierrc"
          "CMakeLists.txt" ".project" "hugo.toml")))

;; Note: nothing binds deadgrep.  `consult-ripgrep' plus embark export
;; and wgrep covers the same ground, so it could go.
(use-package deadgrep :straight t :defer t)

(use-package wgrep :straight t :defer t)

(provide 'fff-emacs-project)
