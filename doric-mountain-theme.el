;;; doric-mountain-theme.el --- Minimalist theme with dark background and earthly tones -*- lexical-binding:t -*-

;; Copyright (C) 2025-2027  Free Software Foundation, Inc.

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

(defconst doric-mountain-palette-partial
  '((cursor "#b7b0eb")
    (bg-main "#383025")
    (fg-main "#e5daa0")
    (border "#7e7479")

    (bg-dim "#514b44")
    (fg-dim "#c8b9ad")

    (bg-inactive "#61574e")
    (fg-inactive "#d2d0ba")

    (bg-alt "#6c5a49")
    (fg-alt "#f0d080")

    (bg-accent-primary "#4c553a")
    (fg-accent-primary "#add48f")

    (bg-accent-secondary "#456b84")
    (fg-accent-secondary "#c8e9ff")

    (red "#e0a47f")
    (green "#90c08f")
    (yellow "#d9a55f")
    (blue "#a0b0eb")
    (magenta "#d2a2c0")
    (cyan "#9bc3c3")

    (bg-red-subtle "#79473f")
    (bg-green-subtle "#4b6441")
    (bg-yellow-subtle "#685730")
    (bg-blue-subtle "#3e497f")
    (bg-magenta-subtle "#673f55")
    (bg-cyan-subtle "#3f5b62")

    (bg-red-intense "#8e534a")
    (bg-green-intense "#5b794e")
    (bg-yellow-intense "#806b3b")
    (bg-blue-intense "#485595")
    (bg-magenta-intense "#7c4c67")
    (bg-cyan-intense "#4c6f77"))
  "Partial palette of `doric-mountain' theme.")

(defconst doric-mountain-palette
  (modus-themes-generate-palette
   doric-mountain-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-mountain' theme.")

(defcustom doric-mountain-palette-user nil
  "User-defined palette entries for `doric-mountain'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-mountain-palette-overrides nil
  "Palette overrides for `doric-mountain'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-mountain
 'doric-themes
 "Minimalist theme with dark background and earthly tones"
 'dark
 'doric-mountain-palette
 'doric-mountain-palette-user
 'doric-mountain-palette-overrides)

(provide 'doric-mountain-theme)
;;; doric-mountain-theme.el ends here
