;;; oj-tests.el --- Test definitions for oj  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/oj.el

;; This program is free software: you can redistribute it and/or modify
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

;; Test definitions for `oj'.


;;; Code:

(require 'cort)
(require 'oj)
(require 'wid-edit)


(cort-deftest oj-judge-options
  '((:equal
     (let ((choices (cdr (get 'oj-default-online-judge 'custom-type))))
       (and (widget-apply (widget-convert (get 'oj-default-online-judge 'custom-type))
                          :match 'codeforces)
            (equal (sort (mapcar (lambda (choice) (symbol-name (car (last choice)))) choices)
                         #'string<)
                   (sort (mapcar (lambda (judge) (symbol-name (car judge))) oj-online-judges)
                         #'string<))))
     t)
    (:equal (oj--shortname-to-url "1000" 'pku) "http://poj.org/problem?id=1000")
    (:equal (oj--shortname-to-url "2020" 'facebook-hacker-cup)
            "https://www.facebook.com/hackercup/2020")
    (:cort-error user-error (oj--shortname-to-url "1349/A/extra"))
    (:cort-error user-error (oj-login "unknown-judge"))))

(cort-deftest oj-non-file
  '((:cort-error user-error (with-temp-buffer (oj-test)))
    (:cort-error user-error (with-temp-buffer (oj-submit)))))

(defun oj-tests--local-test ()
  "Run a compile and test chain through a real shell and a stub judge."
  (let* ((root (make-temp-file "oj tests " t))
         (default-directory (file-name-as-directory root))
         (source (expand-file-name "sum's solution.sh" root))
         (stub (expand-file-name "oj" root))
         (oj-shell-program (executable-find "sh"))
         (shell-file-name "unused-shell")
         (process-environment (copy-sequence process-environment))
         (oj-test-args '("--judge-command" "judge with spaces"))
         (quickrun-option-cmd-alist
          '((:command . "sh") (:exec . ("test -f %s" "%c %s"))))
         (oj-buffer nil)
         shell-buffer)
    (unwind-protect
        (progn
          (with-temp-file source
            (insert "printf 'stub-runtime-ok\\n'\n"))
          (with-temp-file stub
            (insert "#!/bin/sh\n"
                    "test \"$1\" = test && test \"$4\" = -c && "
                    "test \"$2\" = --judge-command && test \"$3\" = 'judge with spaces' "
                    "&& test -f ./marker && exec sh -c \"$5\"\n"))
          (set-file-modes stub #o700)
          (write-region "" nil (expand-file-name "marker" root) nil 'silent)
          (setenv "PATH" (concat root path-separator (getenv "PATH")))
          ;; Start the shell elsewhere so the command must change directory.
          (let ((default-directory temporary-file-directory))
            (save-window-excursion
              (oj-open-shell)
              (setq shell-buffer oj-buffer)
              (with-temp-buffer
                (setq buffer-file-name source)
                (oj-test))))
          (let ((process (get-buffer-process shell-buffer))
                (deadline (+ (float-time) 5))
                found)
            (while (and (not found) (< (float-time) deadline))
              (accept-process-output process 0.05)
              (with-current-buffer shell-buffer
                (setq found (string-match-p "stub-runtime-ok\r?$" (buffer-string)))))
            (list (car (process-command process)) (not (null found)))))
      (when (buffer-live-p shell-buffer)
        (let ((process (get-buffer-process shell-buffer)))
          (when process (delete-process process)))
        (kill-buffer shell-buffer))
      (delete-directory root t))))

(cort-deftest oj-local-test
  '((:equal (oj-tests--local-test) (list (executable-find "sh") t))))

(cort-deftest oj-prepare-workspace
  '((:equal
     (let* ((root (make-temp-file "oj home " t))
            (oj-home-dir (expand-file-name "new contests" root))
            (oj-prepare-args '("--config-file" "a b.toml"))
            scripts)
       (unwind-protect
           (cl-letf (((symbol-function 'oj--exec-script)
                      (lambda (script) (push script scripts)))
                     ((symbol-function 'oj-open-home-dir) #'identity))
             (list (oj-prepare "1349/A")
                   (file-directory-p (expand-file-name "codeforces/1349_A" oj-home-dir))
                   (length scripts)
                   (string-suffix-p (shell-quote-argument "a b.toml") (car scripts))))
         (delete-directory root t)))
     '("codeforces/1349_A" t 1 t))))


;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; oj-tests.el ends here
