;;; doric-jade-theme.el --- Minimalist theme with light background and green hues -*- lexical-binding:t -*-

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

(defconst doric-jade-palette-partial
  '((cursor "#00a093")
    (bg-main "#e2f0c9")
    (fg-main "#25311f")
    (border "#98a09a")

    (bg-dim "#d5e1c0")
    (fg-dim "#6b5a77")

    (bg-inactive "#c2ceb9")
    (fg-inactive "#605258")

    (bg-alt "#74d98f")
    (fg-alt "#006000")

    (bg-accent-primary "#cfe2d4")
    (fg-accent-primary "#106870")

    (bg-accent-secondary "#a5b190")
    (fg-accent-secondary "#3b2a47")

    (red "#990020")
    (green "#006710")
    (yellow "#706000")
    (blue "#003370")
    (magenta "#782050")
    (cyan "#006070")

    (bg-red-subtle "#e4c297")
    (bg-green-subtle "#aed2af")
    (bg-yellow-subtle "#e0d790")
    (bg-blue-subtle "#b9cce0")
    (bg-magenta-subtle "#ddc5da")
    (bg-cyan-subtle "#a0d5d0")

    (bg-red-intense "#ddb179")
    (bg-green-intense "#95c597")
    (bg-yellow-intense "#d8cd73")
    (bg-blue-intense "#9db8d4")
    (bg-magenta-intense "#ceabc9")
    (bg-cyan-intense "#86cac3"))
  "Partial palette of `doric-jade' theme.")

(defconst doric-jade-palette
  (modus-themes-generate-palette
   doric-jade-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-jade' theme.")

(defcustom doric-jade-palette-user nil
  "User-defined palette entries for `doric-jade'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-jade-palette-overrides nil
  "Palette overrides for `doric-jade'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-jade
 'doric-themes
 "Minimalist theme with light background and green hues"
 'light
 'doric-jade-palette
 'doric-jade-palette-user
 'doric-jade-palette-overrides)

(provide 'doric-jade-theme)
;;; doric-jade-theme.el ends here
