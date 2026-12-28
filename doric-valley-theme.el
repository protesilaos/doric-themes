;;; doric-valley-theme.el --- Minimalist theme with dark background and gold+teal hues -*- lexical-binding:t -*-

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

(defconst doric-valley-palette-partial
  '((cursor "#94d0eb")
    (bg-main "#383035")
    (fg-main "#e0d5b7")
    (border "#7a787f")

    (bg-dim "#484040")
    (fg-dim "#af9a97")

    (bg-inactive "#554f52")
    (fg-inactive "#d9cfbe")

    (bg-alt "#3d5e57")
    (fg-alt "#99dec7")

    (bg-accent-primary "#714d4c")
    (fg-accent-primary "#f6c097")

    (bg-accent-secondary "#787670")
    (fg-accent-secondary "#efddd7")

    (red "#eca28f")
    (green "#b9d0aa")
    (yellow "#c0b060")
    (blue "#9fb8e7")
    (magenta "#e9acbf")
    (cyan "#a0c0c0")

    (bg-red-subtle "#693439")
    (bg-green-subtle "#2e553e")
    (bg-yellow-subtle "#514e2f")
    (bg-blue-subtle "#2a3f6d")
    (bg-magenta-subtle "#5a2f40")
    (bg-cyan-subtle "#2f546f")

    (bg-red-intense "#813f46")
    (bg-green-intense "#3b6e50")
    (bg-yellow-intense "#69653d")
    (bg-blue-intense "#344e87")
    (bg-magenta-intense "#723c51")
    (bg-cyan-intense "#396788"))
  "Partial palette of `doric-valley' theme.")

(defconst doric-valley-palette
  (modus-themes-generate-palette
   doric-valley-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-valley' theme.")

(defcustom doric-valley-palette-user nil
  "User-defined palette entries for `doric-valley'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-valley-palette-overrides nil
  "Palette overrides for `doric-valley'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-valley
 'doric-themes
 "Minimalist theme with dark background and gold+teal hues"
 'dark
 'doric-valley-palette
 'doric-valley-palette-user
 'doric-valley-palette-overrides)

(provide 'doric-valley-theme)
;;; doric-valley-theme.el ends here
