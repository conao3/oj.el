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
(require 'format-spec)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)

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

(defcustom oj-package-specs
  '(("oj" . "git+https://github.com/online-judge-tools/oj@v12.0.0")
    ("oj-prepare" . "online-judge-template-generator"))
  "Alist of (EXECUTABLE . SPEC) installed by `oj-install-packages'.
Each SPEC is passed to `pipx install' when EXECUTABLE is missing."
  :group 'oj
  :type '(alist :key-type (string :tag "Executable")
                :value-type (string :tag "pipx package spec")))

(defcustom oj-cookie-jar nil
  "Path to the LWP cookie jar passed to `oj'.
When nil, use \"cookie.jar\" inside `oj-home-dir'.
When `default', let `oj' use its own default cookie jar.
The `oj-prepare' executable always reads the default cookie jar of `oj'.
Set this to the path of that jar to share one session with both tools."
  :group 'oj
  :type '(choice (const :tag "Dedicated cookie.jar in oj-home-dir" nil)
                 (const :tag "Use oj default cookie jar" default)
                 (file :tag "Custom cookie jar file")))

(defcustom oj-cookie-ttl-days 180
  "Number of days until cookies written by `oj-login-cookie' expire."
  :group 'oj
  :type 'integer)

(defcustom oj-test-time-limit nil
  "Time limit in seconds passed to `oj test' via `-t'.
When nil, no `-t' flag is added unless specified in `oj-test-args'."
  :group 'oj
  :type '(choice (const :tag "No time limit" nil)
                 (number :tag "Seconds")))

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

(defvar oj-cookie-defaults
  '((atcoder . ((name . "REVEL_SESSION")
                (domain . ".atcoder.jp")
                (path . "/")
                (secure . t))))
  "Default cookie attributes per judge for `oj-login-cookie'.")

(defvar oj-buffer nil
  "Current shell buffer for `oj' commands.")

(declare-function quickrun--command-key "quickrun" (src))
(declare-function quickrun--command-info "quickrun" (lang))
(declare-function quickrun--template-argument "quickrun" (cmd-info src))
(declare-function quickrun--extract-template "quickrun" (key cmd-info &optional take-list))

;; Quickrun 2.2 used a slash in the names of these helpers.
(declare-function quickrun/command-key "quickrun" (src))
(declare-function quickrun/command-info "quickrun" (lang))
(declare-function quickrun/template-argument "quickrun" (cmd-info src))
(declare-function quickrun/extract-template "quickrun" (key cmd-info &optional take-list))

(defun oj--exec-script (script)
  "Send SCRIPT to the live `oj' shell."
  (oj-open-shell)
  (let ((process (get-buffer-process oj-buffer)))
    (unless (process-live-p process)
      (user-error "The oj shell is not running"))
    (comint-send-string process (concat script "\n"))))

(defun oj--shell-command (&rest args)
  "Build a shell command from literal ARGS."
  (let ((shell-file-name oj-shell-program))
    (mapconcat #'shell-quote-argument args " ")))

(defun oj--join-scripts (&rest scripts)
  "Join all SCRIPTS with \" && \"."
  (string-join scripts " && "))

(defun oj--source-file (&optional save)
  "Return the visited local source file or signal a user error.
When SAVE is non-nil, offer to save changes before using the file."
  (unless (and buffer-file-name (not (file-remote-p buffer-file-name))
               (file-regular-p buffer-file-name))
    (user-error "Visit a saved local solution file first"))
  (when (and save (buffer-modified-p))
    (unless (y-or-n-p "Save the solution first? ")
      (user-error "Save the solution before running this command"))
    (save-buffer))
  buffer-file-name)

(defun oj--quickrun-command-info (file)
  "Return Quickrun's command definition for FILE."
  (unless (require 'quickrun nil t)
    (user-error "Install the Quickrun package to use this command"))
  (let ((key (if (fboundp 'quickrun--command-key)
                 (quickrun--command-key file)
               (quickrun/command-key file))))
    (if (fboundp 'quickrun--command-info)
        (quickrun--command-info key)
      (quickrun/command-info key))))

(defun oj--test-commands-for-info (file info)
  "Return expanded Quickrun commands for FILE using command INFO."
  (let* ((shell-file-name oj-shell-program)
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

(defun oj--test-commands (file)
  "Return expanded Quickrun commands for FILE."
  (oj--test-commands-for-info file (oj--quickrun-command-info file)))

(defun oj--safe-component-p (component)
  "Return non-nil if COMPONENT can be used as a workspace name."
  (let ((decoded (url-unhex-string component)))
    (and (not (member decoded '("" "." "..")))
         (not (string-match-p "[/\\\\[:cntrl:]]" decoded)))))

(defun oj--web-url (url)
  "Parse URL as an absolute HTTP(S) URL with no user information."
  (let ((parsed (ignore-errors (url-generic-parse-url url))))
    (unless (and parsed (member (url-type parsed) '("http" "https"))
                 (not (string-empty-p (or (url-host parsed) "")))
                 (not (url-user parsed)) (not (url-password parsed))
                 (not (string-match-p "[[:space:][:cntrl:]\\\\]" url)))
      (user-error "Expected an absolute HTTP(S) URL without user information"))
    parsed))

(defun oj--web-url-p (value)
  "Return non-nil if VALUE begins with an HTTP(S) URL scheme."
  (let ((case-fold-search t))
    (string-match-p "\\`https?://" value)))

(defun oj--query-id (query)
  "Return the raw value of the first id parameter in QUERY."
  (let ((case-fold-search nil))
    (save-match-data
      (when (and query (string-match "\\(?:\\`\\|&\\)id=\\([^&]*\\)" query))
        (match-string 1 query)))))

(defun oj--url-to-dirs (url)
  "Return workspace components for URL, or (\"test\") for an unknown route.
Keep the established workspace names and leave encoded IDs unchanged."
  (let* ((parsed (oj--web-url url))
         (filename (url-filename parsed))
         (query-start (string-match-p "\\?" filename))
         (query (and query-start (substring filename (1+ query-start))))
         (path (substring filename 0 query-start))
         (segments (split-string (string-remove-suffix
                                  "/" (string-remove-prefix "/" path))
                                 "/" nil))
         (dirs
          (pcase (cons (downcase (url-host parsed)) segments)
            (`("judge.u-aizu.ac.jp" "onlinejudge" "description.jsp")
             (list "aizu" (or (oj--query-id query) "1000")))
            (`("onlinejudge.u-aizu.ac.jp" "courses" ,_ ,_ ,_ ,_ ,id . ,_)
             (list "aizu" id))
            (`("golf.shinh.org" "p.rb")
             (when query
               (list "anrchy-golf" (replace-regexp-in-string "\\+" "_" query))))
            (`("atcoder.jp" "contests" ,contest "tasks" ,task . ,_)
             (list "atcoder" contest task))
            (`("atcoder.jp" "contests" ,contest . ,_)
             (list "atcoder" contest))
            ((or `("codeforces.com" "contest" ,contest "problem" ,task . ,_)
                 `("codeforces.com" "problemset" "problem" ,contest ,task))
             (list "codeforces" (concat contest "_" task)))
            (`("codeforces.com" "contest" ,contest . ,_)
             (list "codeforces" contest))
            (`("csacademy.com" "contest" ,_ "task" ,id . ,_)
             (list "cs-academy" id))
            (`("www.hackerrank.com" "challenges" ,id . ,_)
             (list "hackerrank" id))
            (`("www.hackerrank.com" "contests" ,contest "challenges" ,id . ,_)
             (list "hackerrank" (concat contest "_" id)))
            (`("www.hackerrank.com" "contests" ,contest . ,_)
             (list "hackerrank" contest))
            (`("open.kattis.com" "problems" ,id . ,_) (list "kattis" id))
            (`("poj.org" "problem")
             (when-let* ((id (oj--query-id query))) (list "poj" id)))
            (`("www.topcoder.com" "challenges" ,id . ,_) (list "topcoder" id))
            (`("toph.co" "p" ,id . ,_) (list "toph" id))
            (`("www.codechef.com" "problems" ,id . ,_) (list "codechef" id))
            (`("www.spoj.com" "problems" ,id . ,_) (list "soj" id))
            ((or `("yukicoder.me" "contests" ,id . ,_)
                 `("yukicoder.me" "problems" "no" ,id . ,_))
             (list "yukicoder" id))
            (`("judge.yosupo.jp" "problem" ,id . ,_) (list "library-checker" id)))))
    (when (and dirs (not (and (cl-every #'oj--safe-component-p segments)
                             (cl-every #'oj--safe-component-p dirs))))
      (user-error "URL contains an invalid workspace path"))
    (or dirs '("test"))))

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
                 (cl-every #'oj--safe-component-p args)
                 (not (string-match-p "[[:space:]?#&]" shortname)))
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

(defun oj--workspace-directory (relative)
  "Expand RELATIVE under the local `oj-home-dir', rejecting escapes."
  (let* ((root (expand-file-name oj-home-dir))
         (dir (expand-file-name relative root)))
    (when (or (file-name-absolute-p relative)
              (file-remote-p root)
              (file-remote-p dir))
      (user-error "Workspace must be inside a local oj-home-dir"))
    (let ((true-root (file-name-as-directory (file-truename root)))
          (true-dir (file-name-as-directory (file-truename dir))))
      (unless (string-prefix-p true-root true-dir (file-name-case-insensitive-p root))
        (user-error "Workspace must be inside oj-home-dir"))
      dir)))

(defun oj--args-have-option-p (args options)
  "Return non-nil if ARGS already specifies any option in OPTIONS.
Values may be attached, as in \"--tle=5\" or \"-t5\"."
  (cl-some (lambda (arg)
             (and (stringp arg)
                  (cl-some (lambda (opt)
                             (or (equal arg opt)
                                 (string-prefix-p
                                  (if (string-prefix-p "--" opt) (concat opt "=") opt)
                                  arg)))
                           options)))
           args))

(defun oj--test-time-limit-args ()
  "Return `-t' arguments derived from `oj-test-time-limit', if any."
  (when (and oj-test-time-limit
             (not (oj--args-have-option-p oj-test-args '("-t" "--tle"))))
    (unless (and (numberp oj-test-time-limit) (> oj-test-time-limit 0))
      (user-error "Time limit `oj-test-time-limit' must be nil or a positive number"))
    (list "-t" (number-to-string oj-test-time-limit))))

(defun oj--install-commands ()
  "Return `pipx install' commands for missing tools in `oj-package-specs'."
  (let (commands)
    (dolist (entry oj-package-specs)
      (unless (executable-find (car entry))
        (push (oj--shell-command "pipx" "install" (cdr entry)) commands)))
    (nreverse commands)))

(defun oj--cookie-jar-path (&optional require-file)
  "Return the local cookie jar path, or nil when `oj-cookie-jar' is `default'.
When REQUIRE-FILE is non-nil, signal a user error if no file path is configured."
  (cond
   ((eq oj-cookie-jar 'default)
    (when require-file
      (user-error "Set `oj-cookie-jar' to nil or a local file path to store cookies"))
    nil)
   ((null oj-cookie-jar)
    (oj--workspace-directory "cookie.jar"))
   ((and (stringp oj-cookie-jar) (not (string-empty-p oj-cookie-jar)))
    (let ((path (expand-file-name oj-cookie-jar)))
      (when (file-remote-p path)
        (user-error "Cookie jar must be a local file"))
      path))
   (t
    (user-error "Invalid `oj-cookie-jar' value"))))

(defun oj--oj-global-args ()
  "Return global `oj' CLI arguments for the configured cookie jar."
  (when-let* ((jar (oj--cookie-jar-path)))
    (list "--cookie" jar)))

(defun oj--judge-url (name)
  "Return the validated URL for online judge NAME or a full HTTP(S) URL."
  (let ((url (if (oj--web-url-p name)
                 (progn (oj--web-url name) name)
               (alist-get 'url (alist-get (intern-soft name) oj-online-judges)))))
    (unless url
      (user-error "Unknown online judge: %s" name))
    url))

(defun oj--cookie-defaults-for (name)
  "Return cookie defaults alist for online judge NAME or full URL."
  (or (alist-get (intern-soft name) oj-cookie-defaults)
      (let* ((url (oj--judge-url name))
             (parsed (oj--web-url url)))
        `((domain . ,(concat "." (downcase (url-host parsed))))
          (path . "/")
          (secure . ,(equal (url-type parsed) "https"))))))

(defun oj--lwp-escape (value)
  "Escape VALUE for a double-quoted LWP-Cookies-2.0 field."
  (when (string-match-p "[[:cntrl:]]" value)
    (user-error "Cookie value must not contain control characters"))
  (replace-regexp-in-string "[\\\\\"]" "\\\\\\&" value))

(defun oj--lwp-default-expires (&optional now)
  "Return a UTC LWP expires timestamp `oj-cookie-ttl-days' after NOW."
  (unless (and (integerp oj-cookie-ttl-days) (> oj-cookie-ttl-days 0))
    (user-error "Variable `oj-cookie-ttl-days' must be a positive integer"))
  (format-time-string
   "%Y-%m-%d %H:%M:%SZ"
   (time-add (or now (current-time))
             (seconds-to-time (* oj-cookie-ttl-days 86400)))
   t))

(defun oj--lwp-cookie-line (name value domain &optional path secure expires)
  "Build one LWP-Cookies-2.0 Set-Cookie3 entry.
NAME and VALUE are the cookie name and value for DOMAIN and PATH.
When SECURE is non-nil, mark the cookie secure.  EXPIRES defaults to
`oj-cookie-ttl-days' from now."
  (let ((path* (or path "/"))
        (expires* (or expires (oj--lwp-default-expires))))
    (unless (and (stringp name)
                 (string-match-p "\\`[A-Za-z0-9!#$%&'*+.^_`|~-]+\\'" name))
      (user-error "Invalid cookie name"))
    (unless (and (stringp value) (not (string-empty-p value)))
      (user-error "Cookie value must not be empty"))
    (unless (and (stringp domain)
                 (string-match-p "\\`\\.?[A-Za-z0-9.-]+\\'" domain)
                 (not (member domain '("." "..")))
                 (not (string-match-p "\\.\\." domain)))
      (user-error "Invalid cookie domain: %s" domain))
    (unless (and (stringp path*)
                 (string-prefix-p "/" path*)
                 (not (string-match-p "[[:cntrl:]\";]" path*)))
      (user-error "Invalid cookie path: %s" path*))
    (unless (and (stringp expires*)
                 (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [0-9]\\{2\\}:[0-9]\\{2\\}:[0-9]\\{2\\}Z\\'"
                                 expires*))
      (user-error "Invalid cookie expires timestamp: %s" expires*))
    (format "Set-Cookie3: %s=\"%s\"; path=\"%s\"; domain=\"%s\"; path_spec;%s%s expires=\"%s\"; version=0"
            name
            (oj--lwp-escape value)
            path*
            domain
            (if (string-prefix-p "." domain) " domain_dot;" "")
            (if secure " secure;" "")
            expires*)))

(defun oj--lwp-line-matches-p (line name domain path)
  "Return non-nil if LWP entry LINE matches cookie NAME, DOMAIN, and PATH.
Ignore a leading dot in the domain, so host-only cookies also match.
Quotes around the domain are optional, as in jars written by Python."
  (let ((case-fold-search nil))
    (and (string-prefix-p (concat "Set-Cookie3: " name "=") line)
         (string-match-p
          (concat ";[[:space:]]*path=\"" (regexp-quote path) "\"\\(?:;\\|\\'\\)")
          line)
         (let ((case-fold-search t))
           (string-match-p
            (concat ";[[:space:]]*domain=\"?\\.?"
                    (regexp-quote (string-remove-prefix "." domain))
                    "\"?\\(?:;\\|\\'\\)")
            line)))))

(defun oj--lwp-upsert-cookie (content name value domain &optional path secure expires)
  "Return LWP cookie jar CONTENT with cookie NAME/VALUE for DOMAIN and PATH set.
Replaces any matching entry and preserves all other entries.  SECURE and
EXPIRES are passed to `oj--lwp-cookie-line'."
  (let* ((path* (or path "/"))
         (entry (oj--lwp-cookie-line name value domain path* secure expires))
         (lines (split-string (or content "") "\r?\n" t))
         replaced result)
    (dolist (line lines)
      (cond
       ((string-prefix-p "#LWP-Cookies-" line) nil)
       ((oj--lwp-line-matches-p line name domain path*)
        (unless replaced
          (push entry result)
          (setq replaced t)))
       (t (push line result))))
    (unless replaced
      (push entry result))
    (concat "#LWP-Cookies-2.0\n"
            (mapconcat #'identity (nreverse result) "\n")
            "\n")))

(defun oj--write-cookie-jar (jar-file name value domain &optional path secure expires)
  "Write cookie NAME/VALUE for DOMAIN and PATH into JAR-FILE with mode 0600.
SECURE and EXPIRES are passed to `oj--lwp-upsert-cookie'."
  (let* ((existing (when (file-exists-p jar-file)
                     (with-temp-buffer
                       (insert-file-contents jar-file)
                       (buffer-string))))
         (updated (oj--lwp-upsert-cookie existing name value domain path secure expires)))
    (make-directory (file-name-directory jar-file) t)
    (with-file-modes #o600
      (write-region updated nil jar-file nil 'silent))
    (set-file-modes jar-file #o600)
    jar-file))

(defun oj--parent-dir (path)
  "Return the parent directory to PATH."
  (let ((dir (directory-file-name (expand-file-name path default-directory))))
    (directory-file-name
     (file-name-directory dir))))


;;; Main

;;;###autoload
(defun oj-install-packages ()
  "Install missing CLI tools from `oj-package-specs' via `pipx'."
  (interactive)
  (let ((commands (oj--install-commands)))
    (if (null commands)
        (message "All oj CLI tools are already installed")
      (unless (executable-find "pipx")
        (user-error "Install pipx first (e.g. `brew install pipx' or `pip install --user pipx')"))
      (let ((script (apply #'oj--join-scripts commands)))
        (unless (yes-or-no-p (format "Run `%s'? " script))
          (user-error "Abort install"))
        (oj--exec-script script)))))

;;;###autoload
(defun oj-open-shell ()
  "Display the interactive shell used by `oj', starting it if needed."
  (interactive)
  (let ((directory (if (and (not (file-remote-p default-directory))
                            (file-directory-p default-directory))
                       default-directory
                     (expand-file-name "~/"))))
    (setq oj-buffer (get-buffer-create (format "*oj - %s*" oj-shell-program)))
    (unless (process-live-p (get-buffer-process oj-buffer))
      (with-current-buffer oj-buffer
        (setq default-directory directory)
        (make-comint-in-buffer "oj" oj-buffer oj-shell-program)
        (setq-local comint-process-echoes t)))
    (display-buffer oj-buffer)))

;;;###autoload
(defun oj-open-home-dir (&optional contest)
  "Open the workspace CONTEST under `oj-home-dir'."
  (interactive)
  (let ((dir (oj--workspace-directory (or contest ""))))
    (make-directory dir t)
    (dired dir)))

;;;###autoload
(defun oj-login (name)
  "Log in to the online judge identified by NAME or a full URL.
Note that password login fails on judges protected by CAPTCHA or Cloudflare
Turnstile (such as AtCoder); use `oj-login-cookie' instead."
  (interactive (list (completing-read "Login for: " oj-online-judges)))
  (let ((url (oj--judge-url name)))
    (oj--exec-script
     (apply #'oj--shell-command "oj"
            (append (oj--oj-global-args) (list "login" url) oj-login-args)))))

;;;###autoload
(defun oj-login-cookie (judge cookie-name cookie-value &optional domain path)
  "Store a browser session cookie for JUDGE in `oj-cookie-jar'.
COOKIE-NAME defaults to \"REVEL_SESSION\" for AtCoder.  COOKIE-VALUE is read
via `read-passwd' so it is kept out of minibuffer history and shell logs.
With a prefix argument, also prompt for DOMAIN and PATH."
  (interactive
   (let* ((chosen (completing-read "Cookie login for (default atcoder): "
                                   oj-online-judges nil nil nil nil "atcoder"))
          (judge* (if (string-empty-p chosen) "atcoder" chosen))
          (defaults (oj--cookie-defaults-for judge*))
          (default-name (alist-get 'name defaults))
          (name (read-string
                 (if default-name
                     (format "Cookie name (default %s): " default-name)
                   "Cookie name: ")
                 nil nil default-name))
          (default-domain (alist-get 'domain defaults))
          (default-path (or (alist-get 'path defaults) "/"))
          (dom (if current-prefix-arg
                   (read-string (format "Cookie domain (default %s): " default-domain)
                                nil nil default-domain)
                 default-domain))
          (pth (if current-prefix-arg
                   (read-string (format "Cookie path (default %s): " default-path)
                                nil nil default-path)
                 default-path))
          (val (read-passwd (format "Cookie value for %s (%s): " judge* name))))
     (list judge* name val dom pth)))
  (let* ((defaults (oj--cookie-defaults-for judge))
         (domain* (or domain (alist-get 'domain defaults)))
         (path* (or path (alist-get 'path defaults) "/"))
         (secure (alist-get 'secure defaults))
         (value (string-trim cookie-value "[ \t]+" "[ \t]+"))
         (jar (oj--cookie-jar-path t)))
    (oj--write-cookie-jar jar cookie-name value domain* path* secure)
    (message "Saved %s cookie for %s to %s" cookie-name domain* jar)
    jar))

;;;###autoload
(defun oj-login-check (name)
  "Check whether `oj' is logged in to online judge NAME or full URL.
Runs `oj login --check' synchronously with `oj-cookie-jar', reports the
result via `message', and returns non-nil when logged in."
  (interactive (list (completing-read "Check login for: " oj-online-judges)))
  (let ((url (oj--judge-url name)))
    (unless (executable-find "oj")
      (user-error "Install `oj' first (try M-x oj-install-packages)"))
    (let* ((args (append (oj--oj-global-args) (list "login" "--check" url)))
           (status (with-temp-buffer
                     (apply #'call-process "oj" nil t nil args))))
      (if (eql status 0)
          (progn
            (message "Logged in to %s" url)
            t)
        (message "Not logged in to %s (exit %s)" url status)
        nil))))

;;;###autoload
(defun oj-prepare (name)
  "Prepare a workspace for contest or problem NAME."
  (interactive
   (list (read-string
          (format "Contest shortcode or URL (judge: %s): " oj-default-online-judge))))
  (let* ((url (if (oj--web-url-p name)
                  name
                (oj--shortname-to-url name)))
         (dirs (oj--url-to-dirs url))
         (contestdir (string-join dirs "/"))
         (path (oj--workspace-directory contestdir)))
    (make-directory path t)
    (oj--exec-script
     (oj--join-scripts (oj--shell-command "cd" path)
                       (apply #'oj--shell-command "oj-prepare"
                              url oj-prepare-args)))
    (oj-open-home-dir contestdir)))

(defun oj--sample-files (file)
  "Return the readable local input and expected output paths for FILE."
  (let* ((input (expand-file-name file))
         (output (concat (file-name-sans-extension input) ".out")))
    (unless (and (not (file-remote-p input)) (string-suffix-p ".in" input)
                 (file-regular-p input) (file-readable-p input))
      (user-error "Choose a readable local .in file"))
    (unless (and (file-regular-p output) (file-readable-p output))
      (user-error "No readable matching .out file for %s" (file-name-nondirectory input)))
    (list input output)))

(defun oj--read-sample-file ()
  "Read a sample test input for the current solution."
  (let* ((source (oj--source-file))
         (directory (file-name-directory source))
         (test-directory (expand-file-name "test/" directory)))
    (read-file-name "Test input file: "
                    (if (file-directory-p test-directory)
                        test-directory
                      directory)
                    nil t)))

(defun oj--test-script-commands (file info &optional sample-paths)
  "Return shell commands to compile and test FILE with Quickrun INFO.
When SAMPLE-PATHS is non-nil, pass those paths to `oj test'."
  (let ((commands (catch 'quickrun (oj--test-commands-for-info file info))))
    (when (stringp commands)
      (user-error "Quickrun: %s" commands))
    (unless commands
      (user-error "Quickrun has no command for this solution"))
    (let ((runtime (car (last commands))))
      (cons (oj--shell-command "cd" (file-name-directory file))
            (append (butlast commands)
                    (list (apply #'oj--shell-command "oj" "test"
                                 (append (oj--test-time-limit-args)
                                         oj-test-args
                                         (list "-c" runtime)
                                         (when sample-paths
                                           (cons "--" sample-paths))))))))))

(defun oj--submit-command (file info)
  "Build the shell command to submit FILE using Quickrun INFO."
  (let ((compiler (alist-get :command (and (listp info) info))))
    (apply #'oj--shell-command
           "oj"
           (append (oj--oj-global-args)
                   (list "submit" file)
                   oj-submit-args
                   (when (or (equal "clang" oj-compiler-c)
                             (and (stringp compiler) (string-match-p "clang" compiler)))
                     '("--guess-cxx-compiler" "clang"))
                   (when (or (equal "pypy" oj-compiler-python)
                             (and (stringp compiler) (string-match-p "pypy" compiler)))
                     '("--guess-python-interpreter" "pypy"))))))

;;;###autoload
(defun oj-test (&optional sample)
  "Compile the current solution if needed and run its sample tests.
With a prefix argument, prompt for one .in file and test only that SAMPLE
against the matching .out file."
  (interactive (list (when current-prefix-arg (oj--read-sample-file))))
  (let* ((sample-paths (and sample (oj--sample-files sample)))
         (file (oj--source-file t))
         (info (catch 'quickrun (oj--quickrun-command-info file))))
    (when (stringp info)
      (user-error "Quickrun: %s" info))
    (oj--exec-script
     (apply #'oj--join-scripts
            (oj--test-script-commands file info sample-paths)))))

;;;###autoload
(defun oj-submit ()
  "Submit the current solution file."
  (interactive)
  (let* ((file (oj--source-file t))
         (info (catch 'quickrun (oj--quickrun-command-info file))))
    (when (stringp info)
      (user-error "Quickrun: %s" info))
    (oj--exec-script
     (oj--join-scripts
      (oj--shell-command "cd" (file-name-directory file))
      (oj--submit-command file info)))))

;;;###autoload
(defun oj-test-submit ()
  "Compile, run all sample tests, and submit if every sample passes."
  (interactive)
  (let* ((file (oj--source-file t))
         (info (catch 'quickrun (oj--quickrun-command-info file))))
    (when (stringp info)
      (user-error "Quickrun: %s" info))
    (oj--exec-script
     (apply #'oj--join-scripts
            (append (oj--test-script-commands file info)
                    (list (oj--submit-command file info)))))))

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
