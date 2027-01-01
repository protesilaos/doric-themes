;;; doric-tiger-theme.el --- Minimalist theme with light background and warm colours -*- lexical-binding:t -*-

;; Copyright (C) 2027  Free Software Foundation, Inc.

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

(defconst doric-tiger-palette-partial
  '((cursor "#000000")
    (bg-main "#f0deab")
    (fg-main "#402f3e")
    (border "#a29986")

    (bg-dim "#dfce9f")
    (fg-dim "#485027")

    (bg-inactive "#d2b78f")
    (fg-inactive "#5a483a")

    (bg-alt "#d69f60")
    (fg-alt "#90300f")

    (bg-accent-primary "#dec780")
    (fg-accent-primary "#7e4e0a")

    (bg-accent-secondary "#f6ffcf")
    (fg-accent-secondary "#182007")

    (red "#a02600")
    (green "#406900")
    (yellow "#783400")
    (blue "#183182")
    (magenta "#820145")
    (cyan "#025763")

    (bg-red-subtle "#f2b783")
    (bg-green-subtle "#b4d178")
    (bg-yellow-subtle "#d6c964")
    (bg-blue-subtle "#aac0df")
    (bg-magenta-subtle "#d2c3d0")
    (bg-cyan-subtle "#b5e0c3")

    (bg-red-intense "#efa461")
    (bg-green-intense "#a7c95f")
    (bg-yellow-intense "#d0c14b")
    (bg-blue-intense "#8eabd5")
    (bg-magenta-intense "#c1acbe")
    (bg-cyan-intense "#99d4ac"))
  "Partial palette of `doric-tiger' theme.")

(defconst doric-tiger-palette
  (modus-themes-generate-palette
   doric-tiger-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-tiger' theme.")

(defcustom doric-tiger-palette-user nil
  "User-defined palette entries for `doric-tiger'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-tiger-palette-overrides nil
  "Palette overrides for `doric-tiger'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-tiger
 'doric-themes
 "Minimalist theme with light background and warm colours"
 'light
 'doric-tiger-palette
 'doric-tiger-palette-user
 'doric-tiger-palette-overrides)

(provide 'doric-tiger-theme)
;;; doric-tiger-theme.el ends here
