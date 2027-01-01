;;; doric-cherry-theme.el --- Minimalist theme with light background and pink+purple hues -*- lexical-binding:t -*-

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

(defconst doric-cherry-palette-partial
  '((cursor "#a02050")
    (bg-main "#f7edf1")
    (fg-main "#35292f")
    (border "#c4a7b0")

    (bg-dim "#e5dde0")
    (fg-dim "#675462")

    (bg-inactive "#d7c9d0")
    (fg-inactive "#4e4053")

    (bg-alt "#cc95b7")
    (fg-alt "#683455")

    (bg-accent-primary "#ecc0e4")
    (fg-accent-primary "#a03068")

    (bg-accent-secondary "#b5adb0")
    (fg-accent-secondary "#372432")

    (red "#a00040")
    (green "#006730")
    (yellow "#704000")
    (blue "#203080")
    (magenta "#800060")
    (cyan "#005560")

    (bg-red-subtle "#f2c0c5")
    (bg-green-subtle "#b9e2d0")
    (bg-yellow-subtle "#e0d9b0")
    (bg-blue-subtle "#bbcce8")
    (bg-magenta-subtle "#e0c0e7")
    (bg-cyan-subtle "#c2ebe8")

    (bg-red-intense "#eb9ca4")
    (bg-green-intense "#9cd6bd")
    (bg-yellow-intense "#d5cb93")
    (bg-blue-intense "#9cb5de")
    (bg-magenta-intense "#d1a1dc")
    (bg-cyan-intense "#a2e1dc"))
  "Partial palette of `doric-cherry' theme.")

(defconst doric-cherry-palette
  (modus-themes-generate-palette
   doric-cherry-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-cherry' theme.")

(defcustom doric-cherry-palette-user nil
  "User-defined palette entries for `doric-cherry'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-cherry-palette-overrides nil
  "Palette overrides for `doric-cherry'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-cherry
 'doric-themes
 "Minimalist theme with light background and pink+purple hues"
 'light
 'doric-cherry-palette
 'doric-cherry-palette-user
 'doric-cherry-palette-overrides)

(provide 'doric-cherry-theme)
;;; doric-cherry-theme.el ends here
