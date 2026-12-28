;;; doric-mermaid-theme.el --- Minimalist theme with dark background and blue-grey hues -*- lexical-binding:t -*-

;; Copyright (C) 2025-2026  Free Software Foundation, Inc.

;; Author: Protesilaos <info@protesilaos.com>
;; Maintainer: Protesilaos <info@protesilaos.com>
;; URL: https://github.com/protesilaos/doric-themes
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

(require 'doric-themes)

(defconst doric-mermaid-palette-partial
  '((cursor "#e08ca0")
    (bg-main "#2a2f48")
    (fg-main "#dde0f8")
    (border "#757a90")

    (bg-dim "#3c3e55")
    (fg-dim "#aea7c3")

    (bg-inactive "#4c4f67")
    (fg-inactive "#d8d0e6")

    (bg-alt "#424381")
    (fg-alt "#c4abfe")

    (bg-accent-primary "#573f5d")
    (fg-accent-primary "#e8add2")

    (bg-accent-secondary "#6c6e85")
    (fg-accent-secondary "#ded7f3")

    (red "#eca28f")
    (green "#a0d0ba")
    (yellow "#c0b080")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#693247")
    (bg-green-subtle "#215a46")
    (bg-yellow-subtle "#57442f")
    (bg-blue-subtle "#3f4089")
    (bg-magenta-subtle "#5a2e65")
    (bg-cyan-subtle "#2f4f84")

    (bg-red-intense "#813d57")
    (bg-green-intense "#2b765c")
    (bg-yellow-intense "#6f573c")
    (bg-blue-intense "#494a9e")
    (bg-magenta-intense "#70397e")
    (bg-cyan-intense "#375d9d"))
  "Partial palette of `doric-mermaid' theme.")

(defconst doric-mermaid-palette
  (modus-themes-generate-palette
   doric-mermaid-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-mermaid' theme.")

(defcustom doric-mermaid-palette-user nil
  "User-defined palette entries for `doric-mermaid'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-mermaid-palette-overrides nil
  "Palette overrides for `doric-mermaid'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-mermaid
 'doric-themes
 "Minimalist theme with dark background and blue-grey hues"
 'dark
 'doric-mermaid-palette
 'doric-mermaid-palette-user
 'doric-mermaid-palette-overrides)

(provide 'doric-mermaid-theme)
;;; doric-mermaid-theme.el ends here
