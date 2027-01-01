;;; doric-obsidian-theme.el --- Minimalist theme with dark grey background and rocky hues -*- lexical-binding:t -*-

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

(defconst doric-obsidian-palette-partial
  '((cursor "#eeddbb")
    (bg-main "#181818")
    (fg-main "#e7e7e7")
    (border "#727272")

    (bg-dim "#2f2f2f")
    (fg-dim "#969696")

    (bg-inactive "#3a3a3a")
    (fg-inactive "#bcbcbc")

    (bg-alt "#505050")
    (fg-alt "#b0b0b0")

    (bg-accent-primary "#432f2a")
    (fg-accent-primary "#b59487")

    (bg-accent-secondary "#7f4f7f")
    (fg-accent-secondary "#f6c6f6")

    (red "#eca28f")
    (green "#b9d0aa")
    (yellow "#c0b080")
    (blue "#9fbfe7")
    (magenta "#e9acbf")
    (cyan "#a0c0d0")

    (bg-red-subtle "#5e1f20")
    (bg-green-subtle "#1f492e")
    (bg-yellow-subtle "#504432")
    (bg-blue-subtle "#223567")
    (bg-magenta-subtle "#603254")
    (bg-cyan-subtle "#2f4f54")

    (bg-red-intense "#7b282a")
    (bg-green-intense "#2b6540")
    (bg-yellow-intense "#675840")
    (bg-blue-intense "#2b4383")
    (bg-magenta-intense "#783e69")
    (bg-cyan-intense "#3c666c"))
  "Partial palette of `doric-obsidian' theme.")

(defconst doric-obsidian-palette
  (modus-themes-generate-palette
   doric-obsidian-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-obsidian' theme.")

(defcustom doric-obsidian-palette-user nil
  "User-defined palette entries for `doric-obsidian'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-obsidian-palette-overrides nil
  "Palette overrides for `doric-obsidian'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-obsidian
 'doric-themes
 "Minimalist theme with dark grey background and rocky hues"
 'dark
 'doric-obsidian-palette
 'doric-obsidian-palette-user
 'doric-obsidian-palette-overrides)

(provide 'doric-obsidian-theme)
;;; doric-obsidian-theme.el ends here
