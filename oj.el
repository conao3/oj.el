;;; oj.el --- Run online judge tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.7
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1") (quickrun "2.2"))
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

;; Use M-x oj-prepare to fetch sample tests and M-x oj-test from a
;; source file to run them.  Install the online-judge-tools and
;; online-judge-template-generator command-line tools first.


;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'quickrun)
(require 'format-spec)
(require 'subr-x)

(defgroup oj nil
  "Competitive programming tools client."
  :prefix "oj-"
  :group 'tools
  :link '(url-link :tag "Github" "https://github.com/conao3/oj.el"))

(defcustom oj-shell-program shell-file-name
  "Shell program to run `oj' commands."
  :group 'oj
  :type 'string)

(defcustom oj-home-dir (locate-user-emacs-file "oj")
  "Directory where `oj-prepare' creates contest workspaces."
  :group 'oj
  :type 'directory)

(defcustom oj-compiler-c "gcc"
  "Compiler name to submit for C/C++."
  :group 'oj
  :type '(choice
          (const :tag "gcc/g++" "gcc")
          (const :tag "clang/clang++" "clang")))

(defcustom oj-compiler-python "cpython"
  "Compiler name to submit for Python."
  :group 'oj
  :type '(choice
          (const :tag "cpython" "cpython")
          (const :tag "pypy" "pypy")))

(defcustom oj-login-args nil
  "Args for `oj-login'.

Each string is passed as one command-line argument.

usage: oj login [-h] [-u USERNAME] [-p PASSWORD]
[--check] [--use-browser {always,auto,never}] url

positional arguments:
  url

optional arguments:
  -h, --help            show this help message and exit
  -u USERNAME, --username USERNAME
  -p PASSWORD, --password PASSWORD
  --check               check whether you are logged in or not
  --use-browser {always,auto,never}
                        specify whether it uses a GUI web browser
                        to login or not  (default: auto)"
  :group 'oj
  :type '(repeat string))

(defcustom oj-prepare-args nil
  "Args for `oj-prepare'.

Each string is passed as one command-line argument.

usage: oj-prepare [-h] [-v] [-c COOKIE] [--config-file CONFIG_FILE] url

positional arguments:
  url

optional arguments:
  -h, --help            show this help message and exit
  -v, --verbose
  -c COOKIE, --cookie COOKIE
  --config-file CONFIG_FILE
             default: ~/.config/online-judge-tools/prepare.config.toml"
  :group 'oj
  :type '(repeat string))

(defcustom oj-test-args '()
  "Args for `oj-test'.

Each string is passed as one command-line argument.

Note that the runtime command (`-c') is detected automatically.

usage: oj test [-h] [-c COMMAND] [-f FORMAT] [-d DIRECTORY] [-m
               {simple,side-by-side}] [-S] [--no-rstrip]
               [--rstrip] [-s] [-e ERROR] [-t TLE] [--mle MLE]
               [-i] [-j N] [--print-memory] [--gnu-time GNU_TIME]
               [--no-ignore-backup] [--ignore-backup] [--json]
               [--judge-command JUDGE] [test [test ...]]

positional arguments:
  test                  paths of test cases. (if empty: globbed from --format)

optional arguments:
  -h, --help            show this help message and exit
  -c COMMAND, --command COMMAND
                        your solution to be tested.  (default: \"./a.out\")
  -f FORMAT, --format FORMAT
                        a format string to recognize the relationship of
                        test cases.  (default: \"%s.%e\")
  -d DIRECTORY, --directory DIRECTORY
                        a directory name for test cases (default: test/)
  -m {simple,side-by-side}, --display-mode {simple,side-by-side}
                        mode to display an output with the correct answer
                        (default: simple)
  -S, --side-by-side    display an output and the correct answer with
                        side byside mode
                        (equivalent to --display-mode side-by-side)
  --no-rstrip
  --rstrip              rstrip output before compare (default)
  -s, --silent          don't report output and correct answer even if not AC
                        (for --mode all)
  -e ERROR, --error ERROR
                        check as floating point number: correct if its absolute
                        or relative error doesn't exceed it
  -t TLE, --tle TLE     set the time limit (in second) (default: inf)
  --mle MLE             set the memory limit (in megabyte) (default: inf)
  -i, --print-input     print input cases if not AC
  -j N, --jobs N        specifies the number of jobs to run simultaneously
                        (default: no parallelization)
  --print-memory        print the amount of memory which your program used,
                        even if it is small enough
  --gnu-time GNU_TIME   used to measure memory consumption (default: \"time\")
  --no-ignore-backup
  --ignore-backup       ignore backup files and hidden files
                        (i.e. files like \"*~\", \"\\#*\\#\" and \".*\")
                        (default)
  --json
  --judge-command JUDGE
                        specify judge command instead of default diff judge.
                        See https://online-judge-tools.readthedocs.io/en/
                              master/introduction.en.html
                              #test-for-special-forms-of-problem for details

format string for --format:
  %s                    name
  %e                    extension: \"in\" or \"out\"
  (both %s and %e are required.)

tips:
  You can do similar things with shell: e.g.
 `for f in test/*.in ; do echo $f ; diff <(./a.out < $f) ${f/.in/.out} ; done`"
  :group 'oj
  :type '(repeat string))

(defcustom oj-submit-args '("-y")
  "Args for `oj-submit'.

Each string is passed as one command-line argument.

Note: --guess-cxx-compiler and --guess-python-interpreter is guessed
from `oj-compiler-c' or `oj-compiler-python' or `quickrun' default.

usage: oj submit [-h] [-l LANGUAGE] [--no-guess] [-g]
                 [--no-guess-latest] [--guess-cxx-latest]
                 [--guess-cxx-compiler {gcc,clang,all}]
                 [--guess-python-version {2,3,auto,all}]
                 [--guess-python-interpreter {cpython,pypy,all}]
                 [--format-dos2unix] [--format-rstrip] [-G]
                 [--no-open] [--open] [-w SECOND] [-y] [url] file

positional arguments:
  url                   the URL of the problem to submit.
                        if not given, guessed from history of download command.
  file

optional arguments:
  -h, --help            show this help message and exit
  -l LANGUAGE, --language LANGUAGE
                        narrow down language choices if ambiguous
  --no-guess
  -g, --guess           guess the language for your file (default)
  --no-guess-latest
  --guess-cxx-latest    use the lasest version for C++ (default)
  --guess-cxx-compiler {gcc,clang,all}
                        use the specified C++ compiler if both of GCC and
                        Clang are available (default: gcc)
  --guess-python-version {2,3,auto,all}
                        default: auto
  --guess-python-interpreter {cpython,pypy,all}
                        use the specified Python interpreter if both of CPython
                        and PyPy are available (default: cpython)
  --format-dos2unix     replace CRLF with LF for given file
  --format-rstrip       remove trailing newlines from given file
  -G, --golf            now equivalent to --format-dos2unix --format-rstrip
  --no-open
  --open                open the result page after submission (default)
  -w SECOND, --wait SECOND
                        sleep before submitting
  -y, --yes             don't confirm"
  :group 'oj
  :type '(repeat string))

(defcustom oj-default-online-judge 'codeforces
  "Default online judge service."
  :group 'oj
  :type
  '(choice (const :tag "Aizu Online Judge"      aoj)
           (const :tag "Anarchy Golf"           anrchy-golf)
           (const :tag "Aizu Online Judge (Beta)" aoj2)
           (const :tag "AtCoder"                atcoder)
           (const :tag "Codeforces"             codeforces)
           (const :tag "CS Academy"             cs-academy)
           (const :tag "Facebook Hacker Cup"    facebook)
           (const :tag "HackerRank"             hackerrank)
           (const :tag "HackerRank Contest"     hackerrank-contest)
           (const :tag "Kattis"                 kattis)
           (const :tag "PKU JudgeOnline"        poj)
           (const :tag "Topcoder"               topcoder)
           (const :tag "Toph (Problem Archive)" toph)
           (const :tag "CodeChef"               codechef)
           (const :tag "Sphere online judge"    soj)
           (const :tag "yukicoder"              yukicoder)
           (const :tag "yukicoder Contest"      yukicoder-contest)
           (const :tag "Library Checker"        library-checker)))

(defvar oj-online-judges
  '((aoj                . ((name . "Aizu Online Judge")        (url . "https://onlinejudge.u-aizu.ac.jp/")))
    (aoj2               . ((name . "Aizu Online Judge (Beta)") (url . "https://onlinejudge.u-aizu.ac.jp/courses/")))
    (anrchy-golf        . ((name . "Anarchy Golf")             (url . "http://golf.shinh.org/p.rb?")))
    (atcoder            . ((name . "AtCoder")                  (url . "https://atcoder.jp/contests/")))
    (codeforces         . ((name . "Codeforces")               (url . "https://codeforces.com/contest/")))
    (cs-academy         . ((name . "CS Academy")               (url . "https://csacademy.com/contest/")))
    (facebook           . ((name . "Facebook Hacker Cup")      (url . "https://www.facebook.com/hackercup/")))
    (hackerrank         . ((name . "HackerRank")               (url . "https://www.hackerrank.com/challenges/")))
    (hackerrank-contest . ((name . "HackerRank Contest")       (url . "https://www.hackerrank.com/contests/")))
    (kattis             . ((name . "Kattis")                   (url . "https://open.kattis.com/problems/")))
    (poj                . ((name . "PKU JudgeOnline")          (url . "http://poj.org/problem?id=")))
    (topcoder           . ((name . "Topcoder")                 (url . "https://www.topcoder.com/challenges/")))
    (toph               . ((name . "Toph (Problem Archive)")   (url . "https://toph.co/p/")))
    (codechef           . ((name . "CodeChef")                 (url . "https://www.codechef.com/problems/")))
    (soj                . ((name . "Sphere online judge")      (url . "https://www.spoj.com/problems/")))
    (yukicoder          . ((name . "yukicoder")                (url . "https://yukicoder.me/problems/no/")))
    (yukicoder-contest  . ((name . "yukicoder Contest")        (url . "https://yukicoder.me/contests/")))
    (library-checker    . ((name . "Library Checker")          (url . "https://judge.yosupo.jp/problem/"))))
  "Supported online judges.

- Download sample cases
  (aoj-arena aoj anrchy-golf atcoder codeforces
   cs-academy facebook hackerrank kattis poj toph
   codechef soj yukicoder library-checker)

- Download system cases
  (aoj yukicoder)

- Submit solution source code
  (atcoder codeforces topcoder hackerrank toph)

NOTE: online-judge symbol MUST NOT include slash (\"/\").")


;;; Functions

(defvar oj-buffer nil
  "Current shell buffer for `oj' commands.")

;; Quickrun 2.2 used a slash in the names of these helpers.
(declare-function quickrun/command-key "quickrun" (src))
(declare-function quickrun/command-info "quickrun" (lang))
(declare-function quickrun/template-argument "quickrun" (cmd-info src))
(declare-function quickrun/extract-template "quickrun" (key cmd-info &optional take-list))

(defun oj--exec-script (script)
  "Send SCRIPT to the `oj' shell."
  (oj-open-shell)
  (comint-send-string oj-buffer (concat script "\n")))

(defun oj--shell-command (&rest args)
  "Build a shell command from literal ARGS."
  (mapconcat #'shell-quote-argument args " "))

(defun oj--join-scripts (&rest scripts)
  "Join all SCRIPTS with \" && \"."
  (string-join scripts " && "))

(defun oj--source-file ()
  "Return the visited local source file or signal a user error."
  (unless (and buffer-file-name (not (file-remote-p buffer-file-name))
               (file-regular-p buffer-file-name))
    (user-error "Visit a saved local solution file first"))
  buffer-file-name)

(defun oj--quickrun-command-info (file)
  "Return Quickrun's command definition for FILE."
  (let ((key (if (fboundp 'quickrun--command-key)
                 (quickrun--command-key file)
               (quickrun/command-key file))))
    (if (fboundp 'quickrun--command-info)
        (quickrun--command-info key)
      (quickrun/command-info key))))

(defun oj--test-commands (file)
  "Return expanded Quickrun commands for FILE."
  (let* ((info (oj--quickrun-command-info file))
         (templates (if (fboundp 'quickrun--extract-template)
                        (quickrun--extract-template :exec info t)
                      (quickrun/extract-template :exec info t)))
         (args (if (fboundp 'quickrun--template-argument)
                   (quickrun--template-argument info file)
                 (quickrun/template-argument info file)))
         (spec (mapcar (lambda (arg)
                        (let ((key (aref (car arg) 1))
                              (value (cdr arg)))
                          (cons key
                                (if (memq key '(?c ?o ?a))
                                    value
                                  (shell-quote-argument value)))))
                      args)))
    (mapcar (lambda (template) (format-spec template spec)) templates)))

(defun oj--url-to-dirs (url)
  "Detect suitable dirs from URL."
  (or
   ;; http://judge.u-aizu.ac.jp/onlinejudge/description.jsp?id=ITP1_8_C
   ;; http://judge.u-aizu.ac.jp/onlinejudge/description.jsp
   (and (string-match
         "http://judge.u-aizu.ac.jp/onlinejudge/description.jsp\\?id=\\([^/]+\\)" url)
        `("aizu" ,(match-string 1 url)))
   (and (string-match
         "http://judge.u-aizu.ac.jp/onlinejudge/description.jsp" url)
        `("aizu" "1000"))

   ;; https://onlinejudge.u-aizu.ac.jp/courses/lesson/2/ITP1/1/ITP1_1_A
   (and (string-match
         "https://onlinejudge.u-aizu.ac.jp/courses/[^/]*/[^/]*/[^/]*/[^/]*/\\([^/]+\\)/?" url)
        `("aizu" ,(match-string 1 url)))

   ;; http://golf.shinh.org/p.rb?hello+world
   (and (string-match
         "http://golf.shinh.org/p.rb\\?\\([^/]+\\)" url)
        `("anrchy-golf" ,(replace-regexp-in-string "\\+" "_" (match-string 1 url))))

   ;; https://atcoder.jp/contests/abc167/tasks/abc167_a
   ;; https://atcoder.jp/contests/abc167
   (and (string-match
         "https://atcoder.jp/contests/\\([^/]+\\)/tasks/\\([^/]+\\)/?" url)
        `("atcoder" ,(match-string 1 url) ,(match-string 2 url)))
   (and (string-match
         "https://atcoder.jp/contests/\\([^/]+\\)/?" url)
        `("atcoder" ,(match-string 1 url)))

   ;; https://codeforces.com/contest/1349/problem/A
   (and (string-match
         "https://codeforces.com/contest/\\([^/]+\\)/problem/\\([^/]+\\)/?" url)
        `("codeforces" ,(format "%s_%s" (match-string 1 url) (match-string 2 url))))
   (and (string-match
         "https://codeforces.com/contest/\\([^/]+\\)/?" url)
        `("codeforces" ,(match-string 1 url)))

   ;; https://csacademy.com/contest/interview-archive/task/3-divisible-pairs/
   ;; https://csacademy.com/contest/archive/task/gcd/
   (and (string-match
         "https://csacademy.com/contest/[^/]+/task/\\([^/]+\\)/?" url)
        `("cs-academy" ,(match-string 1 url)))

   ;; https://www.hackerrank.com/challenges/c-tutorial-basic-data-types
   ;; https://www.hackerrank.com/challenges/c-tutorial-basic-data-types/problem
   ;; https://www.hackerrank.com/contests/projecteuler/challenges/euler254/problem
   (and (string-match
         "https://www.hackerrank.com/challenges/\\([^/]+\\)/?\\(problem\\)?" url)
        `("hackerrank" ,(match-string 1 url)))
   (and (string-match
         "https://www.hackerrank.com/contests/\\([^/]+\\)/challenges/\\([^/]+\\)/?\\(problem\\)?" url)
        `("hackerrank" ,(format "%s_%s" (match-string 1 url) (match-string 2 url))))
   (and (string-match
         "https://www.hackerrank.com/contests/\\([^/]+\\)/?" url)
        `("hackerrank" ,(match-string 1 url)))

   ;; https://open.kattis.com/problems/hello
   (and (string-match
         "https://open.kattis.com/problems/\\([^/]+\\)/?" url)
        `("kattis" ,(match-string 1 url)))

   ;; http://poj.org/problem?id=1000
   (and (string-match
         "http://poj.org/problem\\?id=\\([^/]+\\)" url)
        `("poj" ,(match-string 1 url)))

   ;; https://www.topcoder.com/challenges/30125517
   (and (string-match
         "https://www.topcoder.com/challenges/\\([^/]+\\)/?" url)
        `("topcoder" ,(match-string 1 url)))

   ;; https://toph.co/p/count-the-chaos
   (and (string-match
         "https://toph.co/p/\\([^/]+\\)/?" url)
        `("toph" ,(match-string 1 url)))

   ;; https://www.codechef.com/problems/TREEMX
   (and (string-match
         "https://www.codechef.com/problems/\\([^/]+\\)/?" url)
        `("codechef" ,(match-string 1 url)))

   ;; https://www.spoj.com/problems/TEST/
   ;; https://www.spoj.com/problems/PRIME1/
   (and (string-match
         "https://www.spoj.com/problems/\\([^/]+\\)/?" url)
        `("soj" ,(match-string 1 url)))

   ;; https://yukicoder.me/contests/262
   ;; https://yukicoder.me/problems/no/1046
   (and (string-match
         "https://yukicoder.me/contests/\\([^/]+\\)/?" url)
        `("yukicoder" ,(match-string 1 url)))
   (and (string-match
         "https://yukicoder.me/problems/no/\\([^/]+\\)/?" url)
        `("yukicoder" ,(match-string 1 url)))

   ;; https://judge.yosupo.jp/problem/aplusb
   (and (string-match
         "https://judge.yosupo.jp/problem/\\([^/]+\\)/?" url)
        `("library-checker" ,(match-string 1 url)))

   `("test")))

(defun oj--shortname-to-url (shortname &optional judge)
  "Convert SHORTNAME to URL for JUDGE.

  (oj--shortname-to-url \"abc167\" (quote atcoder))
  ;;=> https://atcoder.jp/contests/abc167

  (oj--shortname-to-url \"abc167/a\" (quote atcoder))
  ;;=> https://atcoder.jp/contests/abc167/tasks/abc167_a"
  (let* ((judge* (or judge oj-default-online-judge))
         (judge* (pcase judge*
                   ('facebook-hacker-cup 'facebook)
                   ('pku 'poj)
                   (_ judge*)))
         (args (split-string shortname "/")))
    (unless (and (assq judge* oj-online-judges)
                 (not (cl-intersection args '("" "." "..") :test #'equal)))
      (user-error "Invalid shortcode %s for %s" shortname judge*))
    (cl-case (length args)
      (1
       (concat (alist-get 'url (alist-get judge* oj-online-judges)) shortname))
      (2
       (cl-case judge*
         (atcoder
          (format "https://atcoder.jp/contests/%s/tasks/%s"
                  (nth 0 args)
                  (format "%s_%s" (nth 0 args) (nth 1 args))))
         (codeforces
          (format "https://codeforces.com/contest/%s/problem/%s"
                  (nth 0 args) (nth 1 args)))
         (hackerrank
          (format "https://www.hackerrank.com/contests/%s/challenges/%s"
                  (nth 0 args) (nth 1 args)))
         (otherwise
          (user-error "Slash input (%s) for %s is not supported" shortname judge*))))
      (otherwise (user-error "Invalid shortcode %s" shortname)))))

(defun oj--parent-dir (path)
  "Return the parent directory to PATH."
  (let ((dir (directory-file-name (expand-file-name path default-directory))))
    (directory-file-name
     (file-name-directory dir))))


;;; Main

;;;###autoload
(defun oj-install-packages ()
  "Install `oj', `oj-template', `selenium' pip package via `pip3'."
  (interactive)
  (unless (yes-or-no-p "Install `oj', `oj-template', `selenium' via pip3?")
    (error "Abort install"))
  (let (commands)
    (dolist (elm '(("oj" . "online-judge-tools")
                 ("oj-template" . "online-judge-template-generator")
                 ("selenium" . "selenium")))
      (unless (executable-find (car elm))
        (push (oj--shell-command "pip3" "install" (cdr elm)) commands)))
    (when commands
      (unless (executable-find "pip3")
        (user-error "Install pip3 and ensure it is on Emacs's PATH"))
      (oj--exec-script (apply #'oj--join-scripts (nreverse commands))))))

;;;###autoload
(defun oj-open-shell ()
  "Display the interactive shell used by `oj'."
  (interactive)
  (setq oj-buffer (get-buffer-create (format "*oj - %s*" oj-shell-program)))
  (unless (process-live-p (get-buffer-process oj-buffer))
    (make-comint-in-buffer "oj" oj-buffer oj-shell-program)
    (with-current-buffer oj-buffer
      (setq-local comint-process-echoes t)))
  (display-buffer oj-buffer))

;;;###autoload
(defun oj-open-home-dir (&optional contest)
  "Open `oj-home-dir'/CONTEST."
  (interactive)
  (let ((dir (expand-file-name (or contest "") oj-home-dir)))
    (unless (file-directory-p dir)
      (make-directory dir t))
    (dired dir)))

;;;###autoload
(defun oj-login (name)
  "Log in to the online judge identified by NAME or a full URL."
  (interactive (list (completing-read "Login for: " oj-online-judges)))
  (let ((url (if (string-match-p "\\`https?://" name)
                 name
               (alist-get 'url (alist-get (intern-soft name) oj-online-judges)))))
    (unless url
      (user-error "Unknown online judge: %s" name))
    (oj--exec-script (apply #'oj--shell-command "oj" "login" url oj-login-args))))

;;;###autoload
(defun oj-prepare (name)
  "Prepare a workspace for contest or problem NAME."
  (interactive
   (list (read-string
          (format "Contest shortcode or URL (judge: %s): " oj-default-online-judge))))
  (let* ((url (if (string-match-p "\\`https?://" name)
                  name
                (oj--shortname-to-url name)))
         (dirs (oj--url-to-dirs url))
         (contestdir (string-join dirs "/"))
         (path (expand-file-name contestdir oj-home-dir)))
    (when (cl-intersection dirs '("." "..") :test #'equal)
      (user-error "Invalid workspace path for %s" url))
    (make-directory path t)
    (oj--exec-script
     (oj--join-scripts (oj--shell-command "cd" path)
                       (apply #'oj--shell-command "oj-prepare" url oj-prepare-args)))
    (oj-open-home-dir contestdir)))

;;;###autoload
(defun oj-test ()
  "Compile the current solution if needed and run its sample tests."
  (interactive)
  (let* ((file (oj--source-file))
         (commands (catch 'quickrun (oj--test-commands file))))
    (when (stringp commands)
      (user-error "Quickrun: %s" commands))
    (unless commands
      (user-error "Quickrun has no command for this solution"))
    (let ((runtime (car (last commands))))
      (oj--exec-script
       (apply #'oj--join-scripts
              (oj--shell-command "cd" (file-name-directory file))
              (append (butlast commands)
                      (list (apply #'oj--shell-command "oj" "test"
                                   (append oj-test-args (list "-c" runtime))))))))))

;;;###autoload
(defun oj-submit ()
  "Submit the current solution file."
  (interactive)
  (let* ((file (oj--source-file))
         (info (catch 'quickrun (oj--quickrun-command-info file)))
         (compiler (alist-get :command (and (listp info) info))))
    (when (stringp info)
      (user-error "Quickrun: %s" info))
    (oj--exec-script
     (oj--join-scripts
      (oj--shell-command "cd" (file-name-directory file))
      (apply #'oj--shell-command
             "oj" "submit" file
             (append oj-submit-args
                     (when (or (equal "clang" oj-compiler-c)
                               (and (stringp compiler) (string-match-p "clang" compiler)))
                       '("--guess-cxx-compiler" "clang"))
                     (when (or (equal "pypy" oj-compiler-python)
                               (and (stringp compiler) (string-match-p "pypy" compiler)))
                       '("--guess-python-interpreter" "pypy"))))))))

(defun oj--visit-task (offset)
  "Visit the solution in the task OFFSET positions from the current task."
  (let* ((file (oj--source-file))
         (task (oj--parent-dir file))
         (contest (oj--parent-dir task))
         (dirs (let ((default-directory (file-name-as-directory contest)))
                 (sort (cl-remove-if-not #'file-directory-p
                                         (file-expand-wildcards "*"))
                       #'string<)))
         (position (cl-position (file-name-nondirectory task) dirs :test #'equal))
         (index (and position (+ position offset))))
    (when-let* ((dir (and index (<= 0 index) (nth index dirs)))
                (solution (expand-file-name (file-name-nondirectory file)
                                            (expand-file-name dir contest))))
      (when (file-readable-p solution)
        (find-file solution)))))

;;;###autoload
(defun oj-next ()
  "Open the solution file for the next task."
  (interactive)
  (oj--visit-task 1))

;;;###autoload
(defun oj-prev ()
  "Open the solution file for the previous task."
  (interactive)
  (oj--visit-task -1))

(provide 'oj)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; oj.el ends here
