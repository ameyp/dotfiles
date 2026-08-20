;;;; Packages

(setq package-vc-register-as-project nil) ; Emacs 30

(add-hook 'package-menu-mode-hook #'hl-line-mode)

;; Also read: <https://protesilaos.com/codelog/2022-05-13-emacs-elpa-devel/>
(setq package-archives
      '(("gnu-elpa" . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa" . "https://melpa.org/packages/")))

;; Highest number gets priority (what is not mentioned has priority 0)
(setq package-archive-priorities
      '(("gnu-elpa" . 3)
        ("melpa" . 2)
        ("nongnu" . 1)))

(require 'use-package)
(setq use-package-always-ensure t)

(use-package exec-path-from-shell)
;; From the Dock, Emacs uses /bin/zsh, whose .zshrc execs into an interactive
;; fish and drops the -c command, so the shell returns nothing. Query fish
;; directly with a non-interactive login shell, $TERM set to keep it silent.
(setq exec-path-from-shell-shell-name
      (seq-find #'file-exists-p
                (list (expand-file-name "~/.nix-profile/bin/fish")
                      "/etc/profiles/per-user/aparulek/bin/fish"))
      exec-path-from-shell-arguments '("-l"))
(let ((process-environment (cons "TERM=xterm-256color" process-environment)))
  (exec-path-from-shell-initialize))

;; Disable printing warnings while compiling packages.
(add-to-list 'display-buffer-alist
             '("\\`\\*\\(Warnings\\|Compile-Log\\)\\*\\'"
               (display-buffer-no-window)
               (allow-no-window . t)))

;;(require 'use-package-ensure)
;;(setq use-package-always-ensure t)

(use-package package-build)

(provide 'ameyp-packages)
