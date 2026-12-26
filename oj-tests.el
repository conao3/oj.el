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
    (:cort-error user-error (with-temp-buffer (oj-submit)))
    (:cort-error user-error (with-temp-buffer (oj-test-submit)))))

(defun oj-tests--local-test (select-sample &optional real-quickrun)
  "Run a test chain in a real shell, optionally using REAL-QUICKRUN.
When SELECT-SAMPLE is non-nil, exercise the prefix-argument command path."
  (let* ((root (make-temp-file "oj tests " t))
         (default-directory (file-name-as-directory root))
         (source (expand-file-name "sum's solution.sh" root))
         (sample (expand-file-name "-a sample's.in" root))
         (expected-output (expand-file-name "-a sample's.out" root))
         (stub (expand-file-name "oj" root))
         (oj-shell-program (executable-find "sh"))
         (shell-file-name "unused-shell")
         (process-environment (copy-sequence process-environment))
         (oj-test-args '("--judge-command" "judge with spaces"))
         (oj-buffer nil)
         shell-buffer)
    (unwind-protect
        (progn
          (with-temp-file source
            (insert "read -r value && printf 'result-%s\\n' \"$value\"\n"))
          (with-temp-file sample (insert "chosen\n"))
          (with-temp-file expected-output (insert "result-chosen\n"))
          (with-temp-file stub
            (insert "#!/bin/sh\n"
                    "test \"$1\" = test && test \"$4\" = -c && "
                    "test \"$2\" = --judge-command && test \"$3\" = 'judge with spaces' "
                    "&& test -f ./marker || exit 1\n"
                    "runtime=$5\nshift 5\n"
                    "case $# in\n"
                    "  0) printf 'all\\n' | sh -c \"$runtime\" ;;\n"
                    "  3) test \"$1\" = -- || exit 1\n"
                    "     result=$(sh -c \"$runtime\" < \"$2\") || exit 1\n"
                    "     test \"$result\" = \"$(cat \"$3\")\" && printf '%s\\n' \"$result\" ;;\n"
                    "  *) exit 1 ;;\nesac\n"))
          (set-file-modes stub #o700)
          (write-region "" nil (expand-file-name "marker" root) nil 'silent)
          (setenv "PATH" (concat root path-separator (getenv "PATH")))
          ;; Even after starting in the wrong directory, the test must cd.
          (let ((default-directory temporary-file-directory))
            (save-window-excursion
              (oj-open-shell)
              (setq shell-buffer oj-buffer)
              (with-temp-buffer
                (setq buffer-file-name source)
                (let ((current-prefix-arg (and select-sample '(4))))
                  (cl-letf (((symbol-function 'read-file-name)
                             (lambda (&rest _) sample)))
                    (if real-quickrun
                        (call-interactively #'oj-test)
                      (cl-letf (((symbol-function 'oj--quickrun-command-info)
                                 (lambda (_) nil))
                                ((symbol-function 'quickrun--extract-template)
                                 (lambda (&rest _) '("test -f %s" "%c %s")))
                                ((symbol-function 'quickrun--template-argument)
                                 (lambda (_info file)
                                   (list '("%c" . "sh") (cons "%s" file)))))
                        (call-interactively #'oj-test))))))))
          (let ((process (get-buffer-process shell-buffer))
                (deadline (+ (float-time) 5))
                (expected (if select-sample "result-chosen" "result-all"))
                found)
            (while (and (not found) (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.05)
              (with-current-buffer shell-buffer
                (setq found (string-match-p (concat expected "\r?$")
                                            (buffer-string)))))
            (list (car (process-command process)) (not (null found)))))
      (when (buffer-live-p shell-buffer)
        (let ((process (get-buffer-process shell-buffer)))
          (when process (delete-process process)))
        (kill-buffer shell-buffer))
      (delete-directory root t))))

(cort-deftest oj-local-test
  '((:equal (oj-tests--local-test nil) (list (executable-find "sh") t))
    (:equal (oj-tests--local-test t) (list (executable-find "sh") t))))

(defun oj-tests--sample-error (create)
  "Return the error message `oj-test' signals for an invalid sample.
When CREATE is non-nil, the input exists but its expected output does not."
  (let* ((root (make-temp-file "oj samples " t))
         (input (expand-file-name "sample.in" root)))
    (unwind-protect
        (progn
          (when create (write-region "" nil input nil 'silent))
          (condition-case err (oj-test input)
            (user-error (error-message-string err))))
      (delete-directory root t))))

(cort-deftest oj-selected-sample-validation
  '((:equal (oj-tests--sample-error nil) "Choose a readable local .in file")
    (:equal (oj-tests--sample-error t)
            "No readable matching .out file for sample.in")))

(defun oj-tests--save-modified-source ()
  "Ensure callers can stop instead of testing an older saved version."
  (let ((file (make-temp-file "oj source " nil ".sh"))
        (make-backup-files nil)
        buf)
    (unwind-protect
        (progn
          (setq buf (find-file-noselect file))
          (with-current-buffer buf
            (insert "echo updated\n")
            (let ((refused (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil)))
                             (condition-case nil (oj--source-file t)
                               (user-error 'rejected)))))
              (list refused (buffer-modified-p)
                    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
                      (equal (oj--source-file t) file))
                    (buffer-modified-p)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-file file))))

(cort-deftest oj-save-modified-source
  '((:equal (oj-tests--save-modified-source) '(rejected t t nil))))

(defun oj-tests--test-submit (mode &optional real-quickrun)
  "Run `oj-test-submit' in a real shell for MODE, optionally with REAL-QUICKRUN.
MODE is `pass', `test-fail', or `compile-fail'."
  (let* ((root (make-temp-file "oj submit " t))
         (source (expand-file-name "sum's solution.sh" root))
         (stub (expand-file-name "oj" root))
         (jar (expand-file-name "my cookie.jar" root))
         (test-marker (expand-file-name "test-ran" root))
         (submit-marker (expand-file-name "submitted" root))
         (oj-shell-program (executable-find "sh"))
         (shell-file-name "unused-shell")
         (process-environment (copy-sequence process-environment))
         (oj-cookie-jar jar)
         (oj-test-args '("--tle" "2"))
         (oj-submit-args '("-y" "--no-open"))
         (oj-compiler-c "gcc")
         (oj-compiler-python "cpython")
         (oj-buffer nil)
         shell-buffer)
    (unwind-protect
        (progn
          (with-temp-file source
            (insert (if (eq mode 'test-fail)
                        "printf 'wrong\\n'\n"
                      "printf 'expected\\n'\n")))
          (with-temp-file stub
            (insert "#!/bin/sh\n"
                    "case \"$1\" in\n"
                    "  test)\n"
                    "    printf 'ran' > ./test-ran\n"
                    "    test \"$2\" = --tle && test \"$3\" = 2 && test \"$4\" = -c || exit 1\n"
                    "    out=$(sh -c \"$5\") || exit 1\n"
                    "    test \"$out\" = expected || exit 1\n"
                    "    ;;\n"
                    "  --cookie)\n"
                    "    test \"$2\" = " (shell-quote-argument jar) " || exit 1\n"
                    "    test \"$3\" = submit || exit 1\n"
                    "    shift 3\n"
                    "    printf '%s\\n' \"$@\" > ./submitted\n"
                    "    ;;\n"
                    "  *) exit 1 ;;\n"
                    "esac\n"))
          (set-file-modes stub #o700)
          (setenv "PATH" (concat root path-separator (getenv "PATH")))
          (let ((default-directory temporary-file-directory))
            (save-window-excursion
              (oj-open-shell)
              (setq shell-buffer oj-buffer)
              (with-temp-buffer
                (setq buffer-file-name source)
                (if real-quickrun
                    (call-interactively #'oj-test-submit)
                  (cl-letf (((symbol-function 'oj--quickrun-command-info)
                             (lambda (_) '((:command . "clang++"))))
                            ((symbol-function 'quickrun--extract-template)
                             (lambda (&rest _)
                               (list (if (eq mode 'compile-fail) "false" "test -f %s")
                                     "%c %s")))
                            ((symbol-function 'quickrun--template-argument)
                             (lambda (_info file)
                               (list '("%c" . "sh") (cons "%s" file)))))
                    (call-interactively #'oj-test-submit))))
              (comint-send-string (get-buffer-process shell-buffer)
                                  "printf '%s-%s\\n' oj-sentinel done\n")))
          (let ((process (get-buffer-process shell-buffer))
                (deadline (+ (float-time) 5))
                done)
            (while (and (not done) (process-live-p process)
                        (< (float-time) deadline))
              (accept-process-output process 0.05)
              (with-current-buffer shell-buffer
                (setq done (string-match-p "oj-sentinel-done\r?$"
                                           (buffer-string)))))
            (list (not (null done))
                  (file-exists-p test-marker)
                  (file-exists-p submit-marker)
                  (when (file-exists-p submit-marker)
                    (with-temp-buffer
                      (insert-file-contents submit-marker)
                      (split-string (buffer-string) "\n" t))))))
      (when (buffer-live-p shell-buffer)
        (let ((process (get-buffer-process shell-buffer)))
          (when process (delete-process process)))
        (kill-buffer shell-buffer))
      (delete-directory root t))))

(cort-deftest oj-test-submit
  '((:equal
     (let ((res (oj-tests--test-submit 'pass)))
       (list (nth 0 res) (nth 1 res) (nth 2 res)
             (file-name-nondirectory (car (nth 3 res)))
             (cdr (nth 3 res))))
     '(t t t "sum's solution.sh" ("-y" "--no-open" "--guess-cxx-compiler" "clang")))
    (:equal (oj-tests--test-submit 'test-fail) '(t t nil nil))
    (:equal (oj-tests--test-submit 'compile-fail) '(t nil nil nil))))

(cort-deftest oj-test-submit-guards
  '((:equal
     (let ((file (make-temp-file "oj submit guard " nil ".sh"))
           (make-backup-files nil)
           called buf)
       (unwind-protect
           (progn
             (setq buf (find-file-noselect file))
             (with-current-buffer buf
               (insert "echo unsaved\n")
               (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) nil))
                         ((symbol-function 'oj--exec-script)
                          (lambda (_) (setq called t))))
                 (list (condition-case nil (oj-test-submit) (user-error 'rejected))
                       called))))
         (when (buffer-live-p buf) (kill-buffer buf))
         (delete-file file)))
     '(rejected nil))
    (:equal
     (let ((file (make-temp-file "oj submit quickrun " nil ".sh"))
           called)
       (unwind-protect
           (with-temp-buffer
             (setq buffer-file-name file)
             (cl-letf (((symbol-function 'oj--quickrun-command-info)
                        (lambda (_) (throw 'quickrun "unsupported")))
                       ((symbol-function 'oj--exec-script)
                        (lambda (_) (setq called t))))
               (list (condition-case nil (oj-test-submit) (user-error 'rejected))
                     called)))
         (delete-file file)))
     '(rejected nil))
    (:equal
     (let ((file (make-temp-file "oj submit empty " nil ".sh"))
           called)
       (unwind-protect
           (with-temp-buffer
             (setq buffer-file-name file)
             (cl-letf (((symbol-function 'oj--quickrun-command-info) (lambda (_) nil))
                       ((symbol-function 'oj--test-commands-for-info) (lambda (_ _) nil))
                       ((symbol-function 'oj--exec-script)
                        (lambda (_) (setq called t))))
               (list (condition-case nil (oj-test-submit) (user-error 'rejected))
                     called)))
         (delete-file file)))
     '(rejected nil))))

(cort-deftest oj-submit-flags
  '((:equal
     (let ((file (make-temp-file "oj submit flags " nil ".py"))
           (oj-compiler-c "gcc")
           (oj-compiler-python "pypy")
           (oj-submit-args '("-y" "--wait" "2"))
           scripts)
       (unwind-protect
           (with-temp-buffer
             (setq buffer-file-name file)
             (cl-letf (((symbol-function 'oj--quickrun-command-info)
                        (lambda (_) '((:command . "clang++"))))
                       ((symbol-function 'oj--exec-script)
                        (lambda (script) (push script scripts))))
               (oj-submit)
               (list (length scripts)
                     (not (null (string-match-p "--guess-cxx-compiler clang" (car scripts))))
                     (not (null (string-match-p "--guess-python-interpreter pypy" (car scripts))))
                     (not (null (string-match-p "--wait 2" (car scripts)))))))
         (delete-file file)))
     '(1 t t t))))

(when (require 'quickrun nil t)
  (cort-deftest oj-real-quickrun
    '((:equal
       (let ((quickrun-option-cmd-alist
              '((:command . "sh") (:exec . ("test -f %s" "%c %s")))))
         (oj-tests--local-test nil t))
       (list (executable-find "sh") t))
      (:equal
       (let* ((quickrun-option-cmd-alist
               '((:command . "sh") (:exec . ("test -f %s" "%c %s"))))
              (res (oj-tests--test-submit 'pass t)))
         (list (nth 0 res) (nth 1 res) (nth 2 res)
               (cdr (nth 3 res))))
       '(t t t ("-y" "--no-open"))))))

(cort-deftest oj-prepare-workspace
  '((:equal
     (let* ((root (make-temp-file "oj home " t))
            (oj-home-dir (expand-file-name "new contests" root))
            (oj-cookie-jar nil)
            (oj-prepare-args '("--config-file" "a b.toml"))
            scripts)
       (unwind-protect
           (cl-letf (((symbol-function 'oj--exec-script)
                      (lambda (script) (push script scripts)))
                     ((symbol-function 'oj-open-home-dir) #'identity))
             (list (oj-prepare "1349/A")
                   (file-directory-p (expand-file-name "codeforces/1349_A" oj-home-dir))
                   (length scripts)
                   (string-suffix-p
                    (concat " && "
                            (oj--shell-command
                             "oj-prepare" "https://codeforces.com/contest/1349/problem/A"
                             "--config-file" "a b.toml"))
                    (car scripts))))
         (delete-directory root t)))
     '("codeforces/1349_A" t 1 t))))


(cort-deftest oj-workspace-url-mapping
  '((:equal
     (mapcar #'oj--url-to-dirs
             '("https://AtCoder.jp/contests/abc167/tasks/abc167_a?lang=en#statement"
               "https://atcoder.jp/contests/abc167/"
               "https://atcoder.jp/contests/abc167/standings"
               "https://codeforces.com/contest/1349/problem/A?locale=en"
               "https://codeforces.com/contest/1349/"
               "https://codeforces.com/problemset/problem/1349/A#example"
               "https://www.hackerrank.com/contests/projecteuler/challenges/euler254/problem"
               "https://www.hackerrank.com/challenges/example/problem"
               "https://onlinejudge.u-aizu.ac.jp/courses/lesson/2/ITP1/1/ITP1_1_A"
               "http://judge.u-aizu.ac.jp/onlinejudge/description.jsp?lang=en&id=ITP1_8_C"
               "http://judge.u-aizu.ac.jp/onlinejudge/description.jsp"
               "http://golf.shinh.org/p.rb?hello+world"
               "http://poj.org/problem?id=1000&lang=en"
               "https://open.kattis.com/problems/hello/statistics"
               "https://csacademy.com/contest/archive/task/gcd/"
               "https://www.topcoder.com/challenges/30125517"
               "https://toph.co/p/count-the-chaos"
               "https://www.codechef.com/problems/TREEMX"
               "https://www.spoj.com/problems/TEST/"
               "https://yukicoder.me/contests/262"
               "https://yukicoder.me/problems/no/1046"
               "https://judge.yosupo.jp/problem/aplusb"
               "https://atcoder.jp.example.invalid/contests/abc167"
               "https://example.invalid/https://atcoder.jp/contests/abc167"))
     '(("atcoder" "abc167" "abc167_a")
       ("atcoder" "abc167") ("atcoder" "abc167")
       ("codeforces" "1349_A") ("codeforces" "1349") ("codeforces" "1349_A")
       ("hackerrank" "projecteuler_euler254") ("hackerrank" "example")
       ("aizu" "ITP1_1_A") ("aizu" "ITP1_8_C") ("aizu" "1000")
       ("anrchy-golf" "hello_world") ("poj" "1000") ("kattis" "hello")
       ("cs-academy" "gcd") ("topcoder" "30125517") ("toph" "count-the-chaos")
       ("codechef" "TREEMX") ("soj" "TEST") ("yukicoder" "262")
       ("yukicoder" "1046") ("library-checker" "aplusb") ("test") ("test")))
    (:equal
     (mapcar (lambda (name) (oj--url-to-dirs (oj--shortname-to-url name 'atcoder)))
             '("abc167" "abc167/a"))
     '(("atcoder" "abc167") ("atcoder" "abc167" "abc167_a")))
    (:cort-error user-error (oj--url-to-dirs "https://user@atcoder.jp/contests/a"))
    (:cort-error user-error (oj--url-to-dirs "https:///contests/a"))
    (:cort-error user-error (oj--url-to-dirs "https://atcoder.jp/contests/../tasks/a"))
    (:cort-error user-error (oj--url-to-dirs "https://atcoder.jp/contests/a/tasks/%2e%2E"))
    (:cort-error user-error (oj--url-to-dirs "https://atcoder.jp/contests/a/tasks/a%2fb"))
    (:cort-error user-error (oj--shortname-to-url "1349/A?x=1"))
    (:cort-error user-error (oj--shortname-to-url "1349//A"))))

(cort-deftest oj-query-id
  '((:equal
     (mapcar #'oj--query-id
             '(nil "" "id=" "ID=x&id=2" "xid=1" "id=a&id=b" "x=&id=a=b%20&y"))
     '(nil nil "" "2" nil "a" "a=b%20"))))

(defun oj-tests--workspace-containment ()
  "Reject workspaces escaping through existing directory symlinks."
  (let* ((root (make-temp-file "oj workspaces " t))
         (oj-home-dir (expand-file-name "work" root))
         (outside (expand-file-name "outside" root))
         (inside (expand-file-name "inside" oj-home-dir)))
    (unwind-protect
        (progn
          (make-directory outside)
          (make-directory inside t)
          (make-symbolic-link outside (expand-file-name "codeforces" oj-home-dir))
          (make-symbolic-link inside (expand-file-name "atcoder" oj-home-dir))
          (cl-letf (((symbol-function 'oj--exec-script)
                     (lambda (_) (error "Should not start a shell"))))
            (list (condition-case nil (oj-prepare "1349/A") (user-error 'rejected))
                  (file-exists-p (expand-file-name "1349_A" outside))
                  (equal (oj--workspace-directory "atcoder/abc167")
                         (expand-file-name "atcoder/abc167" oj-home-dir))
                  (equal (oj--workspace-directory "") oj-home-dir))))
      (delete-directory root t))))

(cort-deftest oj-workspace-containment
  '((:equal (oj-tests--workspace-containment) '(rejected nil t t))))

(defun oj-tests--shell-restart ()
  "Verify shell reuse and restart from a deleted source directory."
  (let* ((oj-shell-program (executable-find "sh"))
         (oj-buffer nil)
         (missing (make-temp-file "oj missing " t))
         first second)
    (unwind-protect
        (save-window-excursion
          (let ((default-directory (file-name-as-directory missing)))
            (oj-open-shell)
            (setq first (get-buffer-process oj-buffer))
            (oj-open-shell)
            (let ((reused (eq first (get-buffer-process oj-buffer))))
              (delete-process first)
              (delete-directory missing)
              (oj-open-shell)
              (setq second (get-buffer-process oj-buffer))
              (list reused
                    (and (process-live-p second) (not (eq first second)))
                    (equal (with-current-buffer oj-buffer default-directory)
                           (expand-file-name "~/"))))))
      (when (process-live-p second) (delete-process second))
      (when (process-live-p first) (delete-process first))
      (when (buffer-live-p oj-buffer) (kill-buffer oj-buffer))
      (when (file-directory-p missing) (delete-directory missing)))))

(cort-deftest oj-shell-restart
  '((:equal (oj-tests--shell-restart) '(t t t))))

(defun oj-tests--navigation (layout)
  "Visit existing adjacent solutions under LAYOUT without changing it."
  (let* ((root (make-temp-file "oj navigation " t))
         (one (expand-file-name (concat (nth 0 layout) "/main.sh") root))
         (two (expand-file-name (concat (nth 1 layout) "/main.sh") root))
         visited)
    (unwind-protect
        (progn
          (dolist (file (list one two))
            (make-directory (file-name-directory file) t)
            (write-region "" nil file nil 'silent))
          (cl-letf (((symbol-function 'find-file) (lambda (path) (push path visited))))
            (with-temp-buffer (setq buffer-file-name one) (oj-next))
            (with-temp-buffer (setq buffer-file-name two) (oj-prev))
            (equal visited (list one two))))
      (delete-directory root t))))

(cort-deftest oj-existing-workspace-navigation
  '((:equal (oj-tests--navigation '("atcoder/abc167/abc167_a" "atcoder/abc167/abc167_b")) t)
    (:equal (oj-tests--navigation '("codeforces/1349/A" "codeforces/1349/B")) t)
    (:equal (oj-tests--navigation '("codeforces/1349_A" "codeforces/1349_B")) t)))

(cort-deftest oj-test-time-limit
  '((:equal (let ((oj-test-time-limit nil) (oj-test-args nil))
              (oj--test-time-limit-args))
            nil)
    (:equal (let ((oj-test-time-limit 2.5) (oj-test-args nil))
              (oj--test-time-limit-args))
            '("-t" "2.5"))
    (:equal (let ((oj-test-time-limit 2) (oj-test-args '("-t" "5")))
              (oj--test-time-limit-args))
            nil)
    (:equal (let ((oj-test-time-limit 2) (oj-test-args '("--tle=5")))
              (oj--test-time-limit-args))
            nil)
    (:equal (let ((oj-test-time-limit 2) (oj-test-args '("-t5")))
              (oj--test-time-limit-args))
            nil)
    (:equal (let ((oj-test-time-limit 0) (oj-test-args '("-t5")))
              (oj--test-time-limit-args))
            nil)
    (:cort-error user-error (let ((oj-test-time-limit 0) (oj-test-args nil))
                              (oj--test-time-limit-args)))
    (:cort-error user-error (let ((oj-test-time-limit -1) (oj-test-args nil))
                              (oj--test-time-limit-args)))))

(cort-deftest oj-install-packages
  '((:equal
     (let ((oj-shell-program (executable-find "sh"))
           scripts prompts)
       (cl-letf (((symbol-function 'executable-find)
                  (lambda (cmd) (when (equal cmd "pipx") "/usr/bin/pipx")))
                 ((symbol-function 'yes-or-no-p)
                  (lambda (prompt) (push prompt prompts) t))
                 ((symbol-function 'oj--exec-script)
                  (lambda (script) (push script scripts))))
         (oj-install-packages)
         (list (length scripts)
               (length prompts)
               (not (null (string-match-p
                           (regexp-quote
                            (oj--shell-command
                             "pipx" "install"
                             "git+https://github.com/online-judge-tools/oj@v12.0.0"))
                           (car scripts))))
               (not (null (string-match-p "pipx install online-judge-template-generator" (car scripts))))
               (not (null (string-match-p (regexp-quote (car scripts)) (car prompts)))))))
     '(1 1 t t t))
    (:equal
     (let ((oj-shell-program (executable-find "sh"))
           scripts)
       (cl-letf (((symbol-function 'executable-find)
                  (lambda (cmd) (when (member cmd '("pipx" "oj")) (concat "/usr/bin/" cmd))))
                 ((symbol-function 'yes-or-no-p) (lambda (_) t))
                 ((symbol-function 'oj--exec-script)
                  (lambda (script) (push script scripts))))
         (oj-install-packages)
         scripts))
     '("pipx install online-judge-template-generator"))
    (:equal
     (let (called)
       (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/tool"))
                 ((symbol-function 'yes-or-no-p) (lambda (_) (setq called 'prompt) t))
                 ((symbol-function 'oj--exec-script) (lambda (_) (setq called 'exec))))
         (oj-install-packages)
         called))
     nil)
    (:equal
     (let (called)
       (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
                 ((symbol-function 'oj--exec-script) (lambda (_) (setq called t))))
         (list (condition-case nil (oj-install-packages) (user-error 'missing-pipx))
               called)))
     '(missing-pipx nil))
    (:equal
     (let (called)
       (cl-letf (((symbol-function 'executable-find)
                  (lambda (cmd) (when (equal cmd "pipx") "/usr/bin/pipx")))
                 ((symbol-function 'yes-or-no-p) (lambda (_) nil))
                 ((symbol-function 'oj--exec-script) (lambda (_) (setq called t))))
         (list (condition-case nil (oj-install-packages) (user-error 'aborted))
               called)))
     '(aborted nil))))

(cort-deftest oj-lwp-cookie-format
  '((:equal
     (oj--lwp-upsert-cookie nil "REVEL_SESSION" "abc%3D123" ".atcoder.jp" "/" t "2027-06-15 00:00:00Z")
     (concat "#LWP-Cookies-2.0\n"
             "Set-Cookie3: REVEL_SESSION=\"abc%3D123\"; path=\"/\"; domain=\".atcoder.jp\";"
             " path_spec; domain_dot; secure; expires=\"2027-06-15 00:00:00Z\"; version=0\n"))
    (:equal
     (oj--lwp-upsert-cookie nil "session" "a\"b\\c" "example.com" "/app" nil "2027-06-15 00:00:00Z")
     (concat "#LWP-Cookies-2.0\n"
             "Set-Cookie3: session=\"a\\\"b\\\\c\"; path=\"/app\"; domain=\"example.com\";"
             " path_spec; expires=\"2027-06-15 00:00:00Z\"; version=0\n"))
    (:equal
     (let* ((first (oj--lwp-upsert-cookie nil "REVEL_SESSION" "old" ".AtCoder.jp" "/" t "2027-01-01 00:00:00Z"))
            (second (oj--lwp-upsert-cookie first "other" "keep" ".codeforces.com" "/" t "2027-01-01 00:00:00Z"))
            (third (oj--lwp-upsert-cookie second "REVEL_SESSION" "new" ".atcoder.jp" "/" t "2027-06-15 00:00:00Z")))
       (split-string third "\n" t))
     '("#LWP-Cookies-2.0"
       "Set-Cookie3: REVEL_SESSION=\"new\"; path=\"/\"; domain=\".atcoder.jp\"; path_spec; domain_dot; secure; expires=\"2027-06-15 00:00:00Z\"; version=0"
       "Set-Cookie3: other=\"keep\"; path=\"/\"; domain=\".codeforces.com\"; path_spec; domain_dot; secure; expires=\"2027-01-01 00:00:00Z\"; version=0"))
    (:equal
     (split-string
      (oj--lwp-upsert-cookie
       (concat "#LWP-Cookies-2.0\n"
               "Set-Cookie3: REVEL_SESSION=anonymous; path=\"/\"; domain=atcoder.jp; path_spec; secure; HttpOnly=None; version=0\n"
               "Set-Cookie3: REVEL_SESSION=\"old\"; path=\"/\"; domain=\".atcoder.jp\"; path_spec; domain_dot; secure; version=0\n"
               "Set-Cookie3: REVEL_SESSION=keep; path=\"/\"; domain=notatcoder.jp; path_spec; version=0\n"
               "Set-Cookie3: REVEL_FLASH=keep; path=\"/\"; domain=atcoder.jp; path_spec; version=0\n")
       "REVEL_SESSION" "new" ".atcoder.jp" "/" t "2027-06-15 00:00:00Z")
      "\n" t)
     '("#LWP-Cookies-2.0"
       "Set-Cookie3: REVEL_SESSION=\"new\"; path=\"/\"; domain=\".atcoder.jp\"; path_spec; domain_dot; secure; expires=\"2027-06-15 00:00:00Z\"; version=0"
       "Set-Cookie3: REVEL_SESSION=keep; path=\"/\"; domain=notatcoder.jp; path_spec; version=0"
       "Set-Cookie3: REVEL_FLASH=keep; path=\"/\"; domain=atcoder.jp; path_spec; version=0"))
    (:cort-error user-error (oj--lwp-cookie-line "bad name" "val" ".atcoder.jp"))
    (:cort-error user-error (oj--lwp-cookie-line "REVEL_SESSION" "" ".atcoder.jp"))
    (:cort-error user-error (oj--lwp-cookie-line "REVEL_SESSION" "a\nb" ".atcoder.jp"))
    (:cort-error user-error (oj--lwp-cookie-line "REVEL_SESSION" "val" ".."))
    (:cort-error user-error (oj--lwp-cookie-line "REVEL_SESSION" "val" ".atcoder.jp" "no-slash"))))

(defun oj-tests--login-cookie ()
  "Verify `oj-login-cookie' writes 0600 LWP jars without leaking secrets."
  (let* ((root (make-temp-file "oj cookie " t))
         (oj-home-dir (expand-file-name "work" root))
         (oj-cookie-jar nil)
         (secret-one "secret-val-1")
         (secret-two "secret\"val\\2%3D")
         messages)
    (unwind-protect
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages))))
          (let* ((jar (oj-login-cookie "atcoder" "REVEL_SESSION" (concat " " secret-one " ")))
                 (mode-one (logand (file-modes jar) #o777)))
            (set-file-modes jar #o644)
            (oj-login-cookie "atcoder" "REVEL_SESSION" secret-two)
            (let* ((mode-two (logand (file-modes jar) #o777))
                   (content (with-temp-buffer
                              (insert-file-contents jar)
                              (buffer-string)))
                   (leaked (cl-some (lambda (msg)
                                      (or (string-match-p (regexp-quote secret-one) msg)
                                          (string-match-p (regexp-quote secret-two) msg)))
                                    messages))
                   (python-ok
                    (if (executable-find "python3")
                        (eql 0 (call-process
                                "python3" nil nil nil "-c"
                                "import http.cookiejar, sys; j = http.cookiejar.LWPCookieJar(sys.argv[1]); j.load(ignore_discard=True, ignore_expires=False); cs = list(j); assert len(cs) == 1 and cs[0].name == 'REVEL_SESSION' and cs[0].value == sys.argv[2] and cs[0].domain == '.atcoder.jp' and cs[0].secure"
                                jar secret-two))
                      t)))
              (list (equal jar (expand-file-name "cookie.jar" oj-home-dir))
                    (= mode-one #o600)
                    (= mode-two #o600)
                    (not (string-match-p (regexp-quote secret-one) content))
                    (not leaked)
                    python-ok))))
      (delete-directory root t))))

(cort-deftest oj-login-cookie-and-jar
  '((:equal (oj-tests--login-cookie) '(t t t t t t))
    (:equal (let ((oj-cookie-jar 'default)) (oj--oj-global-args)) nil)
    (:cort-error user-error (let ((oj-cookie-jar 'default))
                              (oj-login-cookie "atcoder" "REVEL_SESSION" "val")))
    (:cort-error user-error (let ((oj-cookie-jar "/ssh:host:/tmp/cookie.jar"))
                              (oj--cookie-jar-path)))))

(defun oj-tests--login-check (exit-code)
  "Verify `oj-login-check' handles EXIT-CODE and passes `--cookie'."
  (let* ((root (make-temp-file "oj check " t))
         (stub (expand-file-name "oj" root))
         (jar (expand-file-name "my cookie.jar" root))
         (args-file (expand-file-name "args.txt" root))
         (oj-cookie-jar jar)
         (exec-path (cons root exec-path))
         (process-environment (copy-sequence process-environment)))
    (unwind-protect
        (progn
          (with-temp-file stub
            (insert "#!/bin/sh\n"
                    "printf '%s\\n' \"$@\" > " (shell-quote-argument args-file) "\n"
                    (format "exit %d\n" exit-code)))
          (set-file-modes stub #o700)
          (setenv "PATH" (concat root path-separator (getenv "PATH")))
          (let ((ok (oj-login-check "atcoder"))
                (recorded (with-temp-buffer
                            (insert-file-contents args-file)
                            (split-string (buffer-string) "\n" t))))
            (list ok (equal recorded (list "--cookie" jar "login" "--check"
                                           "https://atcoder.jp/contests/")))))
      (delete-directory root t))))

(cort-deftest oj-login-check
  '((:equal (oj-tests--login-check 0) '(t t))
    (:equal (oj-tests--login-check 1) '(nil t))
    (:cort-error user-error (oj-login-check "unknown-judge"))
    (:cort-error user-error
                 (cl-letf (((symbol-function 'executable-find) (lambda (_) nil)))
                   (oj-login-check "atcoder")))))


;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; oj-tests.el ends here
