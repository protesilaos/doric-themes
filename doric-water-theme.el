;;; doric-water-theme.el --- Minimalist theme with dark background and blue+teal hues -*- lexical-binding:t -*-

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

(defconst doric-water-palette-partial
  '((cursor "#99ddee")
    (bg-main "#2a283d")
    (fg-main "#edf0f8")
    (border "#8d8c9e")

    (bg-dim "#3a3c4c")
    (fg-dim "#aea6b8")

    (bg-inactive "#4a4a5f")
    (fg-inactive "#d4d9dc")

    (bg-alt "#496278")
    (fg-alt "#c0ddf2")

    (bg-accent-primary "#403f75")
    (fg-accent-primary "#adade0")

    (bg-accent-secondary "#6a6c7c")
    (fg-accent-secondary "#ded6e8")

    (red "#eca28f")
    (green "#a0d0ba")
    (yellow "#c0b080")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#652638")
    (bg-green-subtle "#10533a")
    (bg-yellow-subtle "#54482f")
    (bg-blue-subtle "#32387b")
    (bg-magenta-subtle "#5a2b5f")
    (bg-cyan-subtle "#2f4f6f")

    (bg-red-intense "#803047")
    (bg-green-intense "#167552")
    (bg-yellow-intense "#6c5d3c")
    (bg-blue-intense "#3b4393")
    (bg-magenta-intense "#723679")
    (bg-cyan-intense "#396088"))
  "Partial palette of `doric-water' theme.")

(defconst doric-water-palette
  (modus-themes-generate-palette
   doric-water-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-water' theme.")

(defcustom doric-water-palette-user nil
  "User-defined palette entries for `doric-water'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-water-palette-overrides nil
  "Palette overrides for `doric-water'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-water
 'doric-themes
 "Minimalist theme with dark background and blue+teal hues"
 'dark
 'doric-water-palette
 'doric-water-palette-user
 'doric-water-palette-overrides)

(provide 'doric-water-theme)
;;; doric-water-theme.el ends here
