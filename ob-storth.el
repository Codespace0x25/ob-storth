;;; ob-storth.el --- Org-Babel support for Storth -*- lexical-binding: t; -*-

(require 'ob)
(require 'org-macs)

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
    (:output . :any))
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

(defun org-babel-storth-setup-environment ()
  "Configure the environment used by Storth."
  (when (and org-babel-storth-module-path
             (file-directory-p org-babel-storth-module-path))
    (setenv "STORTHC_MODULE_PATH"
            org-babel-storth-module-path)))

(defun org-babel-execute:storth (body params)
  "Execute Storth source code BODY according to PARAMS."

  (unless (file-executable-p org-babel-storth-command)
    (error "Storth compiler not found or not executable: %s"
           org-babel-storth-command))

  (org-babel-storth-setup-environment)

  (let* ((command (or (cdr (assq :command params))
                      "run"))
         (flags (org-babel-storth-parse-flags
                 (cdr (assq :flags params))))
         (output (cdr (assq :output params)))
         (source-file (org-babel-temp-file "storth-" ".st"))
         (output-file (or output
                          (org-babel-temp-file "storth-bin-")))
	 (args (append
		(list command)
		flags
		(list source-file)
		(when (and (string= command "build")
			   output)
		  (list "-o" output-file))
		'("--quiet"))))

    (unless (member command '("run" "build" "dump"))
      (error "Unknown Storth command: %s" command))

    (with-temp-file source-file
      (insert body))

    (with-temp-buffer
      (let ((exit-code
             (apply #'call-process
                    org-babel-storth-command
                    nil
                    t
                    nil
                    args )))

        (let ((result (buffer-string)))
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
               (let ((result-file
                      (org-babel-temp-file "storth-result-")))
                 (with-temp-file result-file
                   (insert result))
                 (org-babel-import-elisp-from-file result-file)))
             nil nil)))))))

(defun org-babel-prep-session:storth (_session _params)
  "Storth does not currently support Org-Babel sessions."
  (error "Storth does not support Org-Babel sessions"))

(provide 'ob-storth)

;;; ob-storth.el ends here
