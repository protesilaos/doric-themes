;;; doric-coral-theme.el --- Minimalist theme with light background and red+cyan hues -*- lexical-binding:t -*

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

(defconst doric-coral-palette-partial
  '((cursor "#205798")
    (bg-main "#fcf0e5")
    (fg-main "#40282e")
    (border "#c3a8bf")

    (bg-dim "#efe4db")
    (fg-dim "#8f5854")

    (bg-inactive "#e6d5d0")
    (fg-inactive "#514250")

    (bg-alt "#fcb894")
    (fg-alt "#a02016")

    (bg-accent-primary "#c8f0e3")
    (fg-accent-primary "#087078")

    (bg-accent-secondary "#bfb4ab")
    (fg-accent-secondary "#5f2824")

    (red "#a02610")
    (green "#006940")
    (yellow "#753800")
    (blue "#183182")
    (magenta "#820145")
    (cyan "#025763")

    (bg-red-subtle "#f0bca7")
    (bg-green-subtle "#b2e6d8")
    (bg-yellow-subtle "#e6e084")
    (bg-blue-subtle "#baceef")
    (bg-magenta-subtle "#e2c1e0")
    (bg-cyan-subtle "#c0e6f9")

    (bg-red-intense "#eaa284")
    (bg-green-intense "#93dcc9")
    (bg-yellow-intense "#e0d966")
    (bg-blue-intense "#98b6e7")
    (bg-magenta-intense "#d5a5d2")
    (bg-cyan-intense "#98d6f6"))
  "Partial palette of `doric-coral' theme.")

(defconst doric-coral-palette
  (modus-themes-generate-palette
   doric-coral-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-coral' theme.")

(defcustom doric-coral-palette-user nil
  "User-defined palette entries for `doric-coral'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-coral-palette-overrides nil
  "Palette overrides for `doric-coral'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-coral
 'doric-themes
 "Minimalist theme with light background and red+cyan hues"
 'light
 'doric-coral-palette
 'doric-coral-palette-user
 'doric-coral-palette-overrides)

(provide 'doric-coral-theme)
;;; doric-coral-theme.el ends here
