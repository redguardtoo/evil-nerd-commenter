;;; my-byte-compile.el --- syntax check the code  -*- lexical-binding: t -*-

;; Copyright (C) 2022 Chen Bin
;;
;; Author: Chen Bin <chenbin.sh@gmail.com>

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program; if not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;  Syntax check the code.  It's used in Emacs cli.
;;

;;; Code:

;; Treat warnings in our own code as errors.
(setq byte-compile-error-on-warn t)

;; Compile project files only.
(dolist (file (directory-files "." t "\\.el\\'"))
  (unless (file-directory-p file)
    (unless (byte-compile-file file)
      (kill-emacs 1))))

;;; my-byte-compile.el ends here
;;; my-byte-compile.el ends here
