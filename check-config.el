;;; check-config.el --- Check that the config loads and compiles cleanly -*- lexical-binding: t -*-

;; Run by ci-check-config.sh, in batch, on a copy of the config and with an
;; empty home directory: this loads every package, and so runs code that
;; reads and writes their state.
;;
;; check-formatting.el only needs the config to load, which leaves a lot
;; unchecked: `use-package' turns an error in a package's block into a
;; warning, the block of a package that nothing has loaded yet has not run
;; at all, and the body of a function is not looked at until it is called.
;; So this fails when
;;
;; - loading the config raises a warning, which includes the errors
;;   `use-package' catches and the packages it cannot find;
;; - a package the config sets up with `use-package' fails to load, or
;;   raises a warning once it is loaded and its block runs;
;; - a block can never run, because loading its package does not provide a
;;   feature of the name the block waits for;
;; - the byte compiler has a warning about the tangled config or init.el.

;;; Code:

(require 'use-package)
(require 'warnings)
(require 'bytecomp)
(require 'org-element)

(defvar check-config-problems nil
  "The problems found so far, newest first.  Each is a string.")

(defvar check-config-doing "loading the config"
  "What is being done, to say where a warning came from.")

(defvar check-config-compiling nil
  "Non-nil while byte-compiling.
The compiler's warnings are read from its log instead, where they have
line numbers.")

(defun check-config-problem (format-string &rest args)
  "Record the problem that FORMAT-STRING and ARGS describe."
  (push (apply #'format format-string args) check-config-problems))

;;; Warnings

(define-advice display-warning
    (:around (fn type message &optional level buffer-name) check-config)
  "Record the warning as a problem, if Emacs logs it.
Whether it does is up to `warning-minimum-log-level' and
`warning-suppress-log-types', so a warning the config asks not to hear of
is not a problem.  Neither is one of `warning-suppress-types'."
  (let* ((name (or buffer-name "*Warnings*"))
         (size (lambda () (if (get-buffer name) (buffer-size (get-buffer name)) 0)))
         (before (funcall size)))
    (prog1 (funcall fn type message level buffer-name)
      (when (and (> (funcall size) before)
                 (not check-config-compiling)
                 (not (warning-suppress-p type warning-suppress-types)))
        (check-config-problem
         "While %s: %s" check-config-doing
         (with-current-buffer name
           (string-trim (buffer-substring (1+ before) (point-max)))))))))

;;; Packages

(defun check-config--packages ()
  "Return the packages of the `use-package' forms evaluated, in their order."
  (let (names)
    (maphash (lambda (name _) (push name names)) use-package-statistics)
    (sort names
          (lambda (a b)
            (time-less-p
             (gethash :use-package (gethash a use-package-statistics))
             (gethash :use-package (gethash b use-package-statistics)))))))

(defun check-config--configured-p (name)
  "Return non-nil if the `use-package' block of NAME has run to its end."
  (gethash :config (gethash name use-package-statistics)))

(defun check-config-load-packages ()
  "Load every package the config sets up, so that each block has run.
Loading one can evaluate more `use-package' forms, so this goes on until
none is left that has not been tried."
  (let (tried failed name)
    (while (setq name (seq-find (lambda (name)
                                  (not (or (memq name tried)
                                           (check-config--configured-p name))))
                                (check-config--packages)))
      (push name tried)
      (setq check-config-doing (format "loading %s" name))
      (condition-case err
          (let ((function (and (fboundp name) (symbol-function name))))
            (cond
             ((locate-library (symbol-name name)) (require name))
             ;; No library of that name, but a command of another library.
             ((autoloadp function) (autoload-do-load function name))
             ((not function)
              (push name failed)
              ;; Unless `use-package' has said as much already, for a
              ;; package it was to load right away.
              (unless (seq-some (lambda (problem)
                                  (string-search (format "Cannot load %s" name) problem))
                                check-config-problems)
                (check-config-problem
                 "%s: no library or command of that name. Is the package installed?"
                 name)))))
        (error
         (push name failed)
         (check-config-problem "Loading %s: %s" name (error-message-string err)))))
    (let (skipped)
      (dolist (name (check-config--packages))
        (cond
         ((or (check-config--configured-p name) (memq name failed)))
         ;; Loaded, but its block held back: its :if or :after does not
         ;; hold in batch.
         ((featurep name) (push name skipped))
         (t (check-config-problem
             "%s: its use-package block can never run: nothing provides a feature named `%s'"
             name name))))
      (when skipped
        (message "Not set up, as their conditions do not hold in batch: %s"
                 (mapconcat #'symbol-name (nreverse skipped) ", "))))))

;;; Compiling

(defun check-config--blocks (org el)
  "Return where each code block of the file ORG is in its tangled file EL.
Each element is (EL-LINE ORG-LINE COUNT): the block has COUNT lines from
EL-LINE of EL on, which are the lines from ORG-LINE of ORG on."
  (let (blocks)
    (with-temp-buffer
      (insert-file-contents el)
      (let ((tangled (current-buffer)))
        (with-temp-buffer
          (insert-file-contents org)
          (delay-mode-hooks (org-mode))
          (org-element-map (org-element-parse-buffer) 'src-block
            (lambda (block)
              (let* ((lines (split-string (org-element-property :value block) "\n"))
                     (skip (seq-position lines nil (lambda (line _) (string-match-p "[^ \t]" line))))
                     (org-line (and skip
                                    (+ (line-number-at-pos
                                        (org-element-property :post-affiliated block))
                                       1 skip))))
                ;; Blocks are tangled in order, so each is past the last
                ;; one found.  One that is not tangled is not found, or
                ;; found further on, where the lookup below prefers the
                ;; block that is really there.
                (when skip
                  (with-current-buffer tangled
                    (when (save-excursion
                            (re-search-forward
                             (concat "^[ \t]*" (regexp-quote (string-trim (nth skip lines)))
                                     "[ \t]*$")
                             nil t))
                      (goto-char (match-beginning 0))
                      (push (list (line-number-at-pos) org-line (- (length lines) skip))
                            blocks)
                      (forward-line 1))))))))))
    blocks))

(defun check-config--place (file line blocks)
  "Return a name for LINE of FILE: its line in config.org, given BLOCKS."
  (let ((block (seq-find (lambda (block)
                           (and (<= (car block) line)
                                (< line (+ (car block) (nth 2 block)))))
                         blocks)))
    (if block
        (format "config.org:%d" (+ (nth 1 block) (- line (car block))))
      (format "%s:%d" (file-name-nondirectory file) line))))

(defun check-config-compile (file &optional blocks)
  "Byte-compile FILE, and record the compiler's warnings as problems.
With BLOCKS, as `check-config--blocks' returns them, name the lines of
config.org they are about."
  (setq check-config-doing (format "compiling %s" (file-name-nondirectory file)))
  (let* ((output (make-temp-file "check-config" nil ".elc"))
         (byte-compile-dest-file-function (lambda (_source) output))
         ;; Two kinds of warning are of no use here.  `defvar-local' in a
         ;; package's block is not at top level, which is all make-local
         ;; objects to.  And docstrings that macros of packages write can
         ;; be wider than 80 columns.
         (byte-compile-warnings '(not make-local docstrings-wide))
         (check-config-compiling t)
         (log (get-buffer-create byte-compile-log-buffer))
         (start (with-current-buffer log (point-max)))
         ;; The warnings are listed at the end, by their line in config.org.
         (inhibit-message t))
    (unwind-protect
        (unless (byte-compile-file file)
          (check-config-problem "%s: could not be byte-compiled"
                                (file-name-nondirectory file)))
      (delete-file output))
    (with-current-buffer log
      (goto-char start)
      (while (re-search-forward
              "^.+?:\\([0-9]+\\):[0-9]+: \\(?:Warning\\|Error\\): \\(.*\\)$" nil t)
        (let ((line (string-to-number (match-string 1)))
              (text (match-string 2)))
          ;; A long warning goes on over indented lines.
          (while (progn (forward-line 1) (looking-at "^    +\\(.+\\)$"))
            (setq text (concat text " " (match-string 1))))
          (check-config-problem "%s: %s" (check-config--place file line blocks) text))))))

;;; Running the checks

(setq use-package-compute-statistics t)

(message "Loading the config...")
(load (expand-file-name "init.el" user-emacs-directory) nil t)

(message "Loading the packages it has left for later...")
(check-config-load-packages)

;; Now that every package is loaded, the compiler knows their functions,
;; variables and macros, and what is left for it to warn about is the
;; config's own.
(message "Byte-compiling...")
(let ((org (expand-file-name "config.org" user-emacs-directory))
      (el (expand-file-name "config.el" user-emacs-directory))
      (lisp-dir (expand-file-name "lisp" user-emacs-directory)))
  (check-config-compile (expand-file-name "init.el" user-emacs-directory))
  (check-config-compile el (check-config--blocks org el))
  (when (file-directory-p lisp-dir)
    (let ((load-path (cons lisp-dir load-path)))
      (dolist (file (sort (directory-files lisp-dir t "\\.el\\'") #'string<))
        (check-config-compile file)))))

(if (not check-config-problems)
    (progn
      (princ "\n\033[32m✅ The config loads and compiles without errors or warnings\033[0m\n")
      (kill-emacs 0))
  (princ (format "\n\033[31m❌ %d problem%s found:\033[0m\n"
                 (length check-config-problems)
                 (if (cdr check-config-problems) "s" "")))
  (dolist (problem (reverse check-config-problems))
    (princ (format "  %s\n" problem)))
  (kill-emacs 1))

;;; check-config.el ends here
