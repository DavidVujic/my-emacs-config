;;; setup-markdown.el --- Markdown  -*- lexical-binding: t -*-

;;; Commentary:
;; Markdown customizations

;;; Code:

(defun my-markdown-mode-setup ()
  "Make Markdown buffers pleasant to read and write."
  (unless (derived-mode-p 'eca-chat-mode)
    (outline-minor-mode 1)
    (visual-line-mode 1)
    (variable-pitch-mode 1)
    (setq-local line-spacing 0.2)
    (setq-local fill-column 80)
    (display-line-numbers-mode -1)

    (setq-local markdown-asymmetric-header t)
    (setq-local markdown-fontify-code-blocks-natively t)
    (setq-local markdown-hide-markup nil)
    (setq-local markdown-list-indent-width 2)

    (face-remap-add-relative 'markdown-header-face-1
      '(:inherit variable-pitch :weight bold :height 1.8 :foreground "#c0c0c0"))
    (face-remap-add-relative 'markdown-header-face-2
      '(:inherit variable-pitch :weight bold :height 1.5 :foreground "#c0c0c0"))
    (face-remap-add-relative 'markdown-header-face-3
      '(:inherit variable-pitch :weight bold :height 1.3 :foreground "#c0c0c0"))
    (face-remap-add-relative 'markdown-header-face-4
      '(:inherit variable-pitch :weight semi-bold :height 1.15 :foreground "#c0c0c0"))
    (face-remap-add-relative 'markdown-header-face-5
      '(:inherit variable-pitch :weight semi-bold :foreground "#c0c0c0"))
    (face-remap-add-relative 'markdown-header-face-6
      '(:inherit variable-pitch :weight semi-bold :foreground "#c0c0c0"))

    (face-remap-add-relative 'markdown-code-face '(:inherit fixed-pitch))
    (face-remap-add-relative 'markdown-pre-face '(:inherit fixed-pitch))
    (face-remap-add-relative 'markdown-inline-code-face '(:inherit fixed-pitch))
    (face-remap-add-relative 'markdown-table-face '(:inherit fixed-pitch))

    (face-remap-add-relative 'markdown-blockquote-face
      '(:inherit variable-pitch :slant italic :foreground "gray60"))))

(use-package markdown-mode
  :ensure t
  :mode (("\\.md\\'"       . gfm-mode)
         ("\\.markdown\\'" . markdown-mode))
  :init
  (setq markdown-command "pandoc --from=gfm --to=html5 --standalone")
  :hook
  (markdown-mode . my-markdown-mode-setup))

(if (member "Fira Sans" (font-family-list))
    (set-face-attribute 'variable-pitch nil
                        :family "Fira Sans"
                        :height 180))

(provide 'setup-markdown)
;;; setup-markdown.el ends here
