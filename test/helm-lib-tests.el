;;; helm-lib-tests.el --- Tests for Helm lib fns -*- lexical-binding: t -*-

;; Copyright (C) 2012 ~ 2026 Thierry Volpiatto
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for helm-mode.el.

;;; Code:

(require 'ert)
(require 'helm-lib)

(ert-deftest helm-lib-test-flatten-list-1 ()
  (should (equal (helm-flatten-list ["foo" ["bar" "baz"] ("x" ("y" "r" "u")) "z"])
                 '("foo" "bar" "baz" "x" "y" "r" "u" "z"))))

(ert-deftest helm-lib-test-flatten-list-2 ()
  (should (equal (helm-flatten-list '(1 (2 . 3) nil (4 5 (6) 7) 8 (9 . 10) [foo bar]))
                 '(1 2 3 4 5 6 7 8 9 10 foo bar))))

(ert-deftest helm-lib-test-basedir ()
  (should
   (and
    (string= (helm-basedir "~" t)
             "/home/")
    (string= (helm-basedir "/home/user/foo/bar/baz/else/foo.txt" 3)
             "/home/user/foo/bar/")
    (string= (helm-basedir "/home/user/foo/bar/baz/else/foo.txt" t)
             "/home/user/foo/bar/baz/else/")
    (string= (helm-basedir "/home/user/foo/bar/baz/else/foo.txt")
             "/home/user/foo/bar/baz/else/")
    (string= (helm-basedir "/home/user/foo/bar/baz/else/" t)
             "/home/user/foo/bar/baz/")
    (string= (helm-basedir "/home/user/foo/bar/baz/else/")
             "/home/user/foo/bar/baz/else/"))))

;;; helm-lib-tests.el ends here
