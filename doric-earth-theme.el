;;; doric-earth-theme.el --- Minimalist theme with light background and brown hues -*- lexical-binding:t -*-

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

(defconst doric-earth-palette-partial
  '((cursor "#770000")
    (bg-main "#f0eddf")
    (fg-main "#30232e")
    (border "#a29986")

    (bg-dim "#dfdfce")
    (fg-dim "#635650")

    (bg-inactive "#d1ceb6")
    (fg-inactive "#504033")

    (bg-alt "#c09fa0")
    (fg-alt "#58383f")

    (bg-accent-primary "#e7d5b9")
    (fg-accent-primary "#74321f")

    (bg-accent-secondary "#9fafbe")
    (fg-accent-secondary "#232650")

    (red "#a03000")
    (green "#206700")
    (yellow "#705200")
    (blue "#103060")
    (magenta "#690f44")
    (cyan "#105f66")

    (bg-red-subtle "#edc8b5")
    (bg-green-subtle "#c0e0b0")
    (bg-yellow-subtle "#e2d8a0")
    (bg-blue-subtle "#bac9e5")
    (bg-magenta-subtle "#e2bfdf")
    (bg-cyan-subtle "#c9e6e0")

    (bg-red-intense "#e5af93")
    (bg-green-intense "#a9d593")
    (bg-yellow-intense "#d9cc82")
    (bg-blue-intense "#9cb2da")
    (bg-magenta-intense "#d5a2d1")
    (bg-cyan-intense "#acd9cf"))
  "Partial palette of `doric-earth' theme.")

(defconst doric-earth-palette
  (modus-themes-generate-palette
   doric-earth-palette-partial
   nil
   nil
   doric-themes-palette-common)
  "Palette of `doric-earth' theme.")

(defcustom doric-earth-palette-user nil
  "User-defined palette entries for `doric-earth'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(defcustom doric-earth-palette-overrides nil
  "Palette overrides for `doric-earth'."
  :group 'doric-themes
  :type '(repeat (list symbol (choice symbol string))))

(modus-themes-theme
 'doric-earth
 'doric-themes
 "Minimalist theme with light background and brown hues"
 'light
 'doric-earth-palette
 'doric-earth-palette-user
 'doric-earth-palette-overrides)

(provide 'doric-earth-theme)
;;; doric-earth-theme.el ends here
