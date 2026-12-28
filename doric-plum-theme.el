;;; doric-plum-theme.el --- Minimalist theme with dark background and pink+purple hues -*- lexical-binding:t -*-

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

(defconst doric-plum-palette-partial
  '((cursor "#c070d0")
    (bg-main "#221832")
    (fg-main "#e2d7e7")
    (border "#6a647e")

    (bg-dim "#302f3c")
    (fg-dim "#a694b1")

    (bg-inactive "#423b53")
    (fg-inactive "#c6c1d3")

    (bg-alt "#5e4170")
    (fg-alt "#cea6d0")

    (bg-accent-primary "#501e3e")
    (fg-accent-primary "#c586ba")

    (bg-accent-secondary "#605f6c")
    (fg-accent-secondary "#d6c4e1")

    (red "#eca28f")
    (green "#b9d0aa")
    (yellow "#c0b080")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#602338")
    (bg-green-subtle "#124638")
    (bg-yellow-subtle "#50442f")
    (bg-blue-subtle "#3a386b")
    (bg-magenta-subtle "#5a2f40")
    (bg-cyan-subtle "#2f495f")

    (bg-red-intense "#7c2d48")
    (bg-green-intense "#1a6753")
    (bg-yellow-intense "#68583d")
    (bg-blue-intense "#464482")
    (bg-magenta-intense "#723c51")
    (bg-cyan-intense "#3b5c78"))
  "Partial palette of `doric-plum' theme.")

(defconst doric-plum-palette
  (modus-themes-generate-palette
   doric-plum-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-plum' theme.")

(defcustom doric-plum-palette-user nil
  "User-defined palette entries for `doric-plum'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-plum-palette-overrides nil
  "Palette overrides for `doric-plum'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-plum
 'doric-themes
 "Minimalist theme with dark background and pink+purple hues"
 'dark
 'doric-plum-palette
 'doric-plum-palette-user
 'doric-plum-palette-overrides)

(provide 'doric-plum-theme)
;;; doric-plum-theme.el ends here
