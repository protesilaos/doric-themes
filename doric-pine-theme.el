;;; doric-pine-theme.el --- Minimalist theme with dark background and woody+earthly hues -*- lexical-binding:t -*-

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

(defconst doric-pine-palette-partial
  '((cursor "#c0a27a")
    (bg-main "#303f2d")
    (fg-main "#d0e2c8")
    (border "#8c997f")

    (bg-dim "#40503d")
    (fg-dim "#bcbeaf")

    (bg-inactive "#575f4b")
    (fg-inactive "#cdd9be")

    (bg-alt "#70523a")
    (fg-alt "#c8b399")

    (bg-accent-primary "#305d42")
    (fg-accent-primary "#b0d593")

    (bg-accent-secondary "#70806d")
    (fg-accent-secondary "#eceedf")

    (red "#e8a28f")
    (green "#82cc9f")
    (yellow "#c4b980")
    (blue "#8fbae5")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#683c2b")
    (bg-green-subtle "#386230")
    (bg-yellow-subtle "#5e5732")
    (bg-blue-subtle "#2e3c69")
    (bg-magenta-subtle "#52313f")
    (bg-cyan-subtle  "#225161")

    (bg-red-intense "#824b35")
    (bg-green-intense "#467a3c")
    (bg-yellow-intense "#766d3e")
    (bg-blue-intense "#394a82")
    (bg-magenta-intense "#6a3f51")
    (bg-cyan-intense  "#2c687d"))
  "Partial palette of `doric-pine' theme.")

(defconst doric-pine-palette
  (modus-themes-generate-palette
   doric-pine-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-pine' theme.")

(defcustom doric-pine-palette-user nil
  "User-defined palette entries for `doric-pine'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-pine-palette-overrides nil
  "Palette overrides for `doric-pine'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-pine
 'doric-themes
 "Minimalist theme with dark background and woody+earthly hues"
 'dark
 'doric-pine-palette
 'doric-pine-palette-user
 'doric-pine-palette-overrides)

(provide 'doric-pine-theme)
;;; doric-pine-theme.el ends here
