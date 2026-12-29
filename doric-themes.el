;;; doric-themes.el --- Highly legible minimalist themes with precise typography -*- lexical-binding:t -*-

;; Copyright (C) 2025-2026  Free Software Foundation, Inc.

;; Author: Protesilaos <info@protesilaos.com>
;; Maintainer: Protesilaos <info@protesilaos.com>
;; URL: https://github.com/protesilaos/doric-themes
;; Version: 1.4.0
;; Package-Requires: ((emacs "28.1") (modus-themes "5.0.0"))
;; Keywords: faces, theme, accessibility

;; This file is NOT part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; A collection of highly legible, minimalist themes.  If you want
;; something more colourful, use my `ef-themes'.  For a "good default"
;; theme, try my `modus-themes'.
;;
;; The backronym of the `doric-themes' is: Doric Only Really
;; Intensifies Conservatively ... themes.

;;; Code:

(require 'modus-themes)

(defconst doric-themes-light-themes
  '(doric-almond
    doric-beach
    doric-cherry
    doric-coral
    doric-earth
    doric-jade
    doric-light
    doric-lilac
    doric-marble
    doric-meadow
    doric-oak
    doric-siren
    doric-tiger
    doric-wind)
  "Light themes.")

(defconst doric-themes-dark-themes
  '(doric-borage
    doric-copper
    doric-dark
    doric-fire
    doric-lion
    doric-magma
    doric-mermaid
    doric-mountain
    doric-obsidian
    doric-pine
    doric-plum
    doric-valley
    doric-walnut
    doric-water)
  "Dark themes.")

(defconst doric-themes-collection
  (append doric-themes-light-themes doric-themes-dark-themes)
  "Symbols of all the Doric themes.")

(defgroup doric-themes nil
  "Highly legible minimalist themes with precise typography."
  :group 'faces
  :link '(url-link :tag "Sample pictures" "https://protesilaos.com/emacs/doric-themes-pictures"))

(define-obsolete-variable-alias
  'doric-themes-to-toggle
  'modus-themes-to-toggle
  "2.0.0")

(define-obsolete-variable-alias
  'doric-themes-to-rotate
  'modus-themes-to-rotate
  "2.0.0")

(define-obsolete-variable-alias
  'doric-themes-after-load-theme-hook
  'modus-themes-after-load-theme-hook
  "2.0.0")

(define-obsolete-variable-alias
  'doric-themes-post-load-hook
  'modus-themes-after-load-theme-hook
  "2.0.0")

(define-obsolete-function-alias
  'doric-themes-load-theme
  'modus-themes-load-theme
  "2.0.0")

(defvar doric-themes--declared-p nil)

(defconst doric-themes-with-properties
  '((doric-almond doric-themes "Minimalist theme with light background and green+magenta hues" light doric-almond-palette doric-almond-palette-user nil)
    (doric-beach doric-themes "Minimalist theme with light background and gold+teal hues" light doric-beach-palette doric-beach-palette-user nil)
    (doric-cherry doric-themes "Minimalist theme with light background and pink+purple hues" light doric-cherry-palette doric-cherry-palette-user nil)
    (doric-coral doric-themes "Minimalist theme with light background and red+cyan hues" light doric-coral-palette doric-coral-palette-user nil)
    (doric-earth doric-themes "Minimalist theme with light background and brown hues" light doric-earth-palette doric-earth-palette-user nil)
    (doric-jade doric-themes "Minimalist theme with light background and green hues" light doric-jade-palette doric-jade-palette-user nil)
    (doric-light doric-themes "Minimalist theme with light background and cool hues" light doric-light-palette doric-light-palette-user nil)
    (doric-lilac doric-themes "Minimalist theme with light background and green+purple hues" light doric-lilac-palette doric-lilac-palette-user nil)
    (doric-marble doric-themes "Minimalist theme with light grey background and rocky hues" light doric-marble-palette doric-marble-palette-user nil)
    (doric-meadow doric-themes "Minimalist theme with light background and green+yellow hues" light doric-meadow-palette doric-meadow-palette-user nil)
    (doric-oak doric-themes "Minimalist theme with light background and woody+earthly hues" light doric-oak-palette doric-oak-palette-user nil)
    (doric-siren doric-themes "Minimalist theme with light blue-grey background and marine hues" light doric-siren-palette doric-siren-palette-user nil)
    (doric-tiger doric-themes "Minimalist theme with light background and warm colours" light doric-tiger-palette doric-tiger-palette-user nil)
    (doric-wind doric-themes "Minimalist theme with light background and green+teal hues" light doric-wind-palette doric-wind-palette-user nil)
    (doric-borage doric-themes "Minimalist theme with dark background and orange+green hues" dark doric-borage-palette doric-borage-palette-user nil)
    (doric-copper doric-themes "Minimalist theme with dark background and orange hues" dark doric-copper-palette doric-copper-palette-user nil)
    (doric-dark doric-themes "Minimalist theme with dark background and cool hues" dark doric-dark-palette doric-dark-palette-user nil)
    (doric-fire doric-themes "Minimalist theme with dark background and orange hues" dark doric-fire-palette doric-fire-palette-user nil)
    (doric-lion doric-themes "Minimalist theme with dark background and warm colours" dark doric-lion-palette doric-lion-palette-user nil)
    (doric-magma doric-themes "Minimalist theme with dark background and red hues" dark doric-magma-palette doric-magma-palette-user nil)
    (doric-mermaid doric-themes "Minimalist theme with dark background and blue-grey hues" dark doric-mermaid-palette doric-mermaid-palette-user nil)
    (doric-mountain doric-themes "Minimalist theme with dark background and earthly tones" dark doric-mountain-palette doric-mountain-palette-user nil)
    (doric-obsidian doric-themes "Minimalist theme with dark grey background and rocky hues" dark doric-obsidian-palette doric-obsidian-palette-user nil)
    (doric-pine doric-themes "Minimalist theme with dark background and woody+earthly hues" dark doric-pine-palette doric-pine-palette-user nil)
    (doric-plum doric-themes "Minimalist theme with dark background and pink+purple hues" dark doric-plum-palette doric-plum-palette-user nil)
    (doric-valley doric-themes "Minimalist theme with dark background and gold+teal hues" dark doric-valley-palette doric-valley-palette-user nil)
    (doric-walnut doric-themes "Minimalist theme with dark background and green+brown hues" dark doric-walnut-palette doric-walnut-palette-user nil)
    (doric-water doric-themes "Minimalist theme with dark background and blue+teal hues" dark doric-water-palette doric-water-palette-user nil))
  "The Doric themes with their properties.")

(defun doric-themes-declare-themes ()
  "Declare the Doric themes."
  (unless doric-themes--declared-p
    (dolist (theme doric-themes-with-properties)
      (apply #'modus-themes-declare theme)
      (modus-themes-register (car theme)))
    (setq doric-themes--declared-p t)))

(doric-themes-declare-themes)

(defconst doric-themes-palette-common
  '((fringe unspecified)
    (keybind fg-alt)
    (name fg-alt)
    (identifier fg-dim)

    (fg-prompt fg-alt)

    (bg-region bg-alt)
    (fg-region fg-alt)

    (bg-paren-match bg-accent-secondary)
    (fg-paren-match fg-accent-secondary)
    (bg-paren-expression bg-dim)

    (accent-0 fg-accent-primary)
    (accent-1 fg-alt)
    (accent-2 fg-accent-primary)
    (accent-3 fg-alt)

    (builtin fg-dim)
    (comment fg-accent-primary)
    (constant fg-main)
    (docstring fg-dim)
    (fnname fg-main)
    (fnname-call fg-main)
    (keyword fg-alt)
    (preprocessor fg-dim)
    (property fg-dim)
    (rx-backslash fg-alt)
    (rx-construct fg-accent-primary)
    (string fg-dim)
    (type fg-dim)
    (variable fg-main)
    (variable-use fg-main)

    (bg-completion bg-accent-primary)
    (fg-completion fg-accent-primary)
    (fg-completion-match-0 fg-alt)
    (fg-completion-match-1 fg-alt)
    (fg-completion-match-2 fg-alt)
    (fg-completion-match-3 fg-alt)

    (bg-hl-line bg-accent-primary)
    (bg-hover bg-accent-primary)
    (bg-hover-secondary bg-accent-secondary)

    (date-common fg-accent-primary)
    (date-deadline red)
    (date-deadline-subtle red-faint)
    (date-event fg-inactive)
    (date-holiday magenta)
    (date-holiday-other blue)
    (date-range fg-accent-primary)
    (date-scheduled yellow)
    (date-scheduled-subtle yellow-faint)
    (date-weekday fg-main)
    (date-weekend fg-dim)

    (fg-link fg-accent-primary)
    (underline-link border)

    (fg-link-visited fg-dim)
    (underline-link-visited border)

    (fg-link-symbolic fg-dim)
    (underline-link-symbolic border)

    (bg-mode-line-active bg-alt)
    (fg-mode-line-active fg-alt)
    (border-mode-line-active border)

    (bg-mode-line-inactive bg-dim)
    (fg-mode-line-inactive fg-dim)
    (border-mode-line-inactive border)

    (bg-prominent-err bg-red-subtle)
    (bg-prominent-note bg-cyan-subtle)
    (bg-prominent-warning bg-yellow-subtle)

    (underline-err red)
    (underline-note cyan)
    (underline-warning yellow)

    (bg-added-fringe bg-green-subtle)
    (bg-changed-fringe bg-yellow-subtle)
    (bg-removed-fringe bg-red-subtle)

    (fg-heading-0 fg-main)
    (fg-heading-1 fg-main)
    (fg-heading-2 fg-main)
    (fg-heading-3 fg-main)
    (fg-heading-4 fg-main)
    (fg-heading-5 fg-main)
    (fg-heading-6 fg-main)
    (fg-heading-7 fg-main)
    (fg-heading-8 fg-main)

    (bg-search-current bg-yellow-intense)
    (fg-search-current yellow-faint)
    (bg-search-lazy bg-cyan-subtle)
    (fg-search-lazy cyan-faint)
    (bg-search-static bg-magenta-subtle)
    (fg-search-static magenta-faint)

    (bg-search-rx-group-0 bg-accent-primary)
    (fg-search-rx-group-0 fg-accent-primary)
    (bg-search-rx-group-1 bg-accent-secondary)
    (fg-search-rx-group-1 fg-accent-secondary)
    (bg-search-rx-group-2 bg-accent-primary)
    (fg-search-rx-group-2 fg-accent-primary)
    (bg-search-rx-group-3 bg-accent-secondary)
    (fg-search-rx-group-3 fg-accent-secondary)

    (bg-line-number-active unspecified)
    (bg-line-number-inactive unspecified)
    (fg-line-number-active fg-main)

    (bg-prose-block-delimiter bg-inactive)
    (fg-prose-block-delimiter fg-inactive)
    (fg-prose-code fg-alt)
    (fg-prose-verbatim fg-dim)
    (prose-tag fg-dim)
    (prose-table fg-alt)
    (prose-table-formula fg-accent-primary)

    (mail-cite-0 fg-dim)
    (mail-cite-1 fg-alt)
    (mail-cite-2 fg-dim)
    (mail-cite-3 fg-alt)
    (mail-part fg-dim)
    (mail-recipient fg-alt)
    (mail-subject fg-alt)
    (mail-other fg-alt))
  "Common palette entries for all Doric themes.")

;;;; Limit the Modus themes to only Doric themes

;;;###autoload
(define-minor-mode doric-themes-take-over-modus-themes-mode
  "When enabled, all Modus themes commands consider only Doric themes.
Alternatively, use the commands `doric-themes-rotate', `doric-themes-select',
`doric-themes-load-random', `doric-themes-load-random-dark',
`doric-themes-load-random-light', `doric-themes-list-colors',
`doric-themes-list-colors-current'.  They are all designed to only consider
Doric themes."
  :global t
  :init-value nil)

(cl-defmethod modus-themes-get-themes (&context (doric-themes-take-over-modus-themes-mode (eql t)))
  "Return list of Doric themes, per `doric-themes-take-over-modus-themes-mode'."
  (if-let* ((themes (modus-themes-get-all-known-themes 'doric-themes))
            (sorted-a-z (sort themes #'string-lessp))
            (sorted-light-dark (modus-themes-sort sorted-a-z 'light)))
      sorted-light-dark
    doric-themes-collection))

;;;; Convenience commands

;;;###autoload (autoload 'doric-themes-toggle "doric-themes")
(modus-themes-define-derivative-command doric-themes toggle)

;;;###autoload (autoload 'doric-themes-rotate "doric-themes")
(modus-themes-define-derivative-command doric-themes rotate)

;;;###autoload (autoload 'doric-themes-select "doric-themes")
(modus-themes-define-derivative-command doric-themes select)

;;;###autoload (autoload 'doric-themes-select-dark "doric-themes")
(modus-themes-define-derivative-command doric-themes select-dark)

;;;###autoload (autoload 'doric-themes-select-light "doric-themes")
(modus-themes-define-derivative-command doric-themes select-light)

;;;###autoload (autoload 'doric-themes-load-random "doric-themes")
(modus-themes-define-derivative-command doric-themes load-random)

;;;###autoload (autoload 'doric-themes-load-random-dark "doric-themes")
(modus-themes-define-derivative-command doric-themes load-random-dark)

;;;###autoload (autoload 'doric-themes-load-random-light "doric-themes")
(modus-themes-define-derivative-command doric-themes load-random-light)

;;;###autoload (autoload 'doric-themes-list-colors "doric-themes")
(modus-themes-define-derivative-command doric-themes list-colors)

;;;###autoload (autoload 'doric-themes-list-colors-current "doric-themes")
(modus-themes-define-derivative-command doric-themes list-colors-current)

(make-obsolete 'doric-themes-with-colors 'modus-themes-with-colors "2.0.0")

;;;; Add themes from package to path

;;;###autoload
(when load-file-name
  (let ((dir (file-name-directory load-file-name)))
    (unless (file-equal-p dir (expand-file-name "themes/" data-directory))
      (add-to-list 'custom-theme-load-path dir))))

(provide 'doric-themes)
;;; doric-themes.el ends here
