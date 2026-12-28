;;; doric-copper-theme.el --- Minimalist theme with dark background and orange hues -*- lexical-binding:t -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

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

(defconst doric-copper-palette-partial
  '((cursor "#74e0ab")
    (bg-main "#44312e")
    (fg-main "#e7d0bf")
    (border "#85787f")

    (bg-dim "#584040")
    (fg-dim "#9aa3af")

    (bg-inactive "#654f52")
    (fg-inactive "#d0cfc8")

    (bg-alt "#7e462c")
    (fg-alt "#e2a077")

    (bg-accent-primary "#634047")
    (fg-accent-primary "#d29cb7")

    (bg-accent-secondary "#887070")
    (fg-accent-secondary "#cad3df")

    (red "#eca28f")
    (green "#b9d0aa")
    (yellow "#c0b060")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#6e3417")
    (bg-green-subtle "#445029")
    (bg-yellow-subtle "#624e2f")
    (bg-blue-subtle "#304061")
    (bg-magenta-subtle "#583661")
    (bg-cyan-subtle "#35526f")

    (bg-red-intense "#8d431d")
    (bg-green-intense "#5a6a36")
    (bg-yellow-intense "#7b623b")
    (bg-blue-intense "#3c5079")
    (bg-magenta-intense "#6d4378")
    (bg-cyan-intense "#406386"))
  "Partial palette of `doric-copper' theme.")

(defconst doric-copper-palette
  (modus-themes-generate-palette
   doric-copper-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-copper' theme.")

(defcustom doric-copper-palette-user nil
  "User-defined palette entries for `doric-copper'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-copper-palette-overrides nil
  "Palette overrides for `doric-copper'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-copper
 'doric-themes
 "Minimalist theme with dark background and orange hues"
 'dark
 'doric-copper-palette
 'doric-copper-palette-user
 'doric-copper-palette-overrides)

(provide 'doric-copper-theme)
;;; doric-copper-theme.el ends here
