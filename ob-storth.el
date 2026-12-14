;;; ob-storth.el --- Org-Babel support for Storth -*- lexical-binding: t; -*-

(require 'ob)
(require 'org-macs)
(require 'subr-x)

(defgroup org-babel-storth nil
  "Org-Babel support for Storth."
  :group 'org-babel)

(defcustom org-babel-storth-command
  (expand-file-name "~/.local/storth/bin/storthc")
  "Storth compiler executable."
  :type 'file
  :group 'org-babel-storth)

(defcustom org-babel-storth-module-path
  (expand-file-name "~/.local/storth/modules")
  "Directory containing Storth standard library modules."
  :type 'directory
  :group 'org-babel-storth)

(defvar org-babel-default-header-args:storth
  '((:command . "run")))

(defconst org-babel-header-args:storth
  '((:command . :any)
    (:flags . :any)
    (:output . :any)
    (:main . :any)
    (:import . :any))
  "Storth-specific header arguments.")

(defun org-babel-storth-parse-flags (flags)
  "Convert FLAGS into a list of command-line arguments."
  (cond
   ((null flags) nil)
   ((stringp flags)
    (split-string-and-unquote flags))
   ((listp flags)
    flags)
   (t
    (error "Invalid Storth flags: %S" flags))))

(defun org-babel-storth-parse-imports (imports)
  "Parse IMPORTS into a list of Storth module names."
  (cond
   ((null imports) nil)
   ((stringp imports)
    (split-string-and-unquote imports))
   ((listp imports)
    (mapcan
     (lambda (item)
       (if (stringp item)
           (split-string-and-unquote item)
         (error "Invalid Storth import: %S" item)))
     imports))
   (t
    (error "Invalid Storth imports: %S" imports))))

(defun org-babel-storth-setup-environment ()
  "Configure the environment used by Storth."
  (when (and org-babel-storth-module-path
             (file-directory-p org-babel-storth-module-path))
    (setenv "STORTHC_MODULE_PATH"
            org-babel-storth-module-path)))

(defun org-babel-storth-expand-body (body params)
  "Expand BODY according to Storth-specific PARAMS.

Supports :main yes to generate a main function
and :import to specify imported modules."
  (let* ((main (cdr (assq :main params)))
         (imports (org-babel-storth-parse-imports
                   (cdr (assq :import params))))
         (body (string-trim body))
         (imports-string
          (mapconcat
           (lambda (module)
             (format "#import \"%s\";" module))
           imports
           "\n")))

    (when (string-empty-p body)
      (error "Storth source block is empty"))

    (when (and imports
               (string-match-p "[\"\n\r]" (mapconcat #'identity imports "")))
      (error "Invalid Storth import name"))

    (setq body
          (if (member main '("yes" t))
              (format "pub fn main() -> i32 {\n%s\n    return 0;\n}"
                      (mapconcat
                       (lambda (line)
                         (concat "    " line))
                       (split-string body "\n")
                       "\n"))
            body))

    (if imports
        (concat imports-string "\n\n" body "\n")
      (concat body "\n"))))




(defun org-babel-execute:storth (body params)
  "Execute Storth source code BODY according to PARAMS."

  (unless (file-executable-p org-babel-storth-command)
    (error "Storth compiler not found or not executable: %s"
           org-babel-storth-command))

  (org-babel-storth-setup-environment)

  (let* ((command (or (cdr (assq :command params)) "run"))
         (flags (org-babel-storth-parse-flags
                 (cdr (assq :flags params))))
         (output (cdr (assq :output params)))
         (temp-dir (make-temp-file "/tmp/storth-" t))
         (source-file (expand-file-name "source.st" temp-dir))
         (result-file (expand-file-name "result.el" temp-dir))
         (output-file (when output
                        (expand-file-name output default-directory)))
         (args nil))

    (unwind-protect
        (progn
          (unless (member command '("run" "build" "dump"))
            (error "Unknown Storth command: %s" command))

          (when (and (string= command "build")
                     (null output-file))
            (error "Storth build requires an :output argument"))

          (when (and output-file
                     (not (file-directory-p
                           (file-name-directory output-file))))
            (error "Output directory does not exist"))

          (with-temp-file source-file
            (insert (org-babel-storth-expand-body body params)))

          (setq args
                (append
                 (list command)
                 flags
                 (list source-file)
                 (when (string= command "build")
                   (list "-o" output-file))
                 '("--quiet")))

          (let ((default-directory (file-name-as-directory temp-dir)))
            (with-temp-buffer
              (let* ((exit-code
                      (apply #'call-process
                             org-babel-storth-command
                             nil t nil args))
                     (result (buffer-string)))

                (unless (and (integerp exit-code)
                             (zerop exit-code))
                  (error "Storth exited with code %s:\n%s"
                         exit-code result))

                (if (string= command "build")
                    output-file
                  (org-babel-reassemble-table
                   (org-babel-result-cond
                       (cdr (assq :result-params params))
                     result
                     (with-temp-file result-file
                       (insert result))
                     (org-babel-import-elisp-from-file result-file))
                   nil nil))))))

      ;; Remove the entire temporary directory and its contents.
      (when (file-directory-p temp-dir)
        (delete-directory temp-dir t)))))

(defun org-babel-prep-session:storth (_session _params)
  "Storth does not currently support Org-Babel sessions."
  (error "Storth does not support Org-Babel sessions"))

(provide 'ob-storth)

;;; ob-storth.el ends here
