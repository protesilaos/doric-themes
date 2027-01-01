;;; doric-lion-theme.el --- Minimalist theme with dark background and warm colours -*- lexical-binding:t -*-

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

(defconst doric-lion-palette-partial
  '((cursor "#f3cf6f")
    (bg-main "#392716")
    (fg-main "#f8d48c")
    (border "#725841")

    (bg-dim "#403023")
    (fg-dim "#afaf92")

    (bg-inactive "#4b3c2a")
    (fg-inactive "#d0c09e")

    (bg-alt "#604410")
    (fg-alt "#d09b39")

    (bg-accent-primary "#4e2c20")
    (fg-accent-primary "#e08746")

    (bg-accent-secondary "#706073")
    (fg-accent-secondary "#cfcfd2")

    (red "#ec825f")
    (green "#89b75a")
    (yellow "#d5ba50")
    (blue "#7fbad0")
    (magenta "#e98cbf")
    (cyan "#68c2ce")

    (bg-red-subtle "#67340f")
    (bg-green-subtle "#474e1f")
    (bg-yellow-subtle "#694720")
    (bg-blue-subtle "#364267")
    (bg-magenta-subtle "#623540")
    (bg-cyan-subtle "#2f4e5f")

    (bg-red-intense "#894514")
    (bg-green-intense "#616b2a")
    (bg-yellow-intense "#865a28")
    (bg-blue-intense "#42517e")
    (bg-magenta-intense "#79414f")
    (bg-cyan-intense "#3b6278"))
  "Partial palette of `doric-lion' theme.")

(defconst doric-lion-palette
  (modus-themes-generate-palette
   doric-lion-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-lion' theme.")

(defcustom doric-lion-palette-user nil
  "User-defined palette entries for `doric-lion'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-lion-palette-overrides nil
  "Palette overrides for `doric-lion'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-lion
 'doric-themes
 "Minimalist theme with dark background and warm colours"
 'dark
 'doric-lion-palette
 'doric-lion-palette-user
 'doric-lion-palette-overrides)

(provide 'doric-lion-theme)
;;; doric-lion-theme.el ends here
