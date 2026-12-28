;;; doric-wind-theme.el --- Minimalist theme with light background and green+teal hues -*- lexical-binding:t -*-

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

(defconst doric-wind-palette-partial
  '((cursor "#10600b")
    (bg-main "#e8f0e9")
    (fg-main "#000f0f")
    (border "#98a09a")

    (bg-dim "#d5e1d9")
    (fg-dim "#565962")

    (bg-inactive "#c2ced0")
    (fg-inactive "#404248")

    (bg-alt "#94c2bf")
    (fg-alt "#104038")

    (bg-accent-primary "#c7e2c1")
    (fg-accent-primary "#2f6920")

    (bg-accent-secondary "#b5b1a9")
    (fg-accent-secondary "#462922")

    (red "#990020")
    (green "#006740")
    (yellow "#706000")
    (blue "#003370")
    (magenta "#782050")
    (cyan "#006070")

    (bg-red-subtle "#e4c2c7")
    (bg-green-subtle "#a6e0d0")
    (bg-yellow-subtle "#ded9a0")
    (bg-blue-subtle "#bbd1e8")
    (bg-magenta-subtle "#ddc3ef")
    (bg-cyan-subtle "#c0e6e8")

    (bg-red-intense "#d7a5ac")
    (bg-green-intense "#89d6c1")
    (bg-yellow-intense "#d4ce84")
    (bg-blue-intense "#9cbcde")
    (bg-magenta-intense "#caa1e6")
    (bg-cyan-intense "#a1dadd"))
  "Partial palette of `doric-wind' theme.")

(defconst doric-wind-palette
  (modus-themes-generate-palette
   doric-wind-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-wind' theme.")

(defcustom doric-wind-palette-user nil
  "User-defined palette entries for `doric-wind'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-wind-palette-overrides nil
  "Palette overrides for `doric-wind'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-wind
 'doric-themes
 "Minimalist theme with light background and green+teal hues"
 'light
 'doric-wind-palette
 'doric-wind-palette-user
 'doric-wind-palette-overrides)

(provide 'doric-wind-theme)
;;; doric-wind-theme.el ends here
