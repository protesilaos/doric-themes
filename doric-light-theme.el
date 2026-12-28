;;; doric-light-theme.el --- Minimalist theme with light background and cool hues -*- lexical-binding:t -*-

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

(defconst doric-light-palette-partial
  '((cursor "#2266bb")
    (bg-main "#ffffff")
    (fg-main "#000000")
    (border "#b0b0b0")

    (bg-dim "#efeff2")
    (fg-dim "#5a6268")

    (bg-inactive "#dbdce1")
    (fg-inactive "#424d53")

    (bg-alt "#a0bcd0")
    (fg-alt "#213067")

    (bg-accent-primary "#d8f1f3")
    (fg-accent-primary "#084092")

    (bg-accent-secondary "#bfafa2")
    (fg-accent-secondary "#4a2218")

    (red "#a01010")
    (green "#106710")
    (yellow "#60400f")
    (blue "#103077")
    (magenta "#700d50")
    (cyan "#005355")

    (bg-red-subtle "#f0c4c4")
    (bg-green-subtle "#c0e8c2")
    (bg-yellow-subtle "#e9e9a0")
    (bg-blue-subtle "#c4cfe8")
    (bg-magenta-subtle "#e0c2ef")
    (bg-cyan-subtle "#c1ebe4")

    (bg-red-intense "#e8a1a1")
    (bg-green-intense "#a1dda4")
    (bg-yellow-intense "#e2e280")
    (bg-blue-intense "#a5b6dc")
    (bg-magenta-intense "#cfa0e6")
    (bg-cyan-intense "#a1e1d6"))
  "Partial palette of `doric-light' theme.")

(defconst doric-light-palette
  (modus-themes-generate-palette
   doric-light-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-light' theme.")

(defcustom doric-light-palette-user nil
  "User-defined palette entries for `doric-light'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-light-palette-overrides nil
  "Palette overrides for `doric-light'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-light
 'doric-themes
 "Minimalist theme with light background and cool hues"
 'light
 'doric-light-palette
 'doric-light-palette-user
 'doric-light-palette-overrides)

(provide 'doric-light-theme)
;;; doric-light-theme.el ends here
