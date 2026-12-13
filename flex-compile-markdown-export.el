;;; flex-compile-markdown-export.el --- ;;; Pandoc-based Markdown compiler  -*- lexical-binding: t; -*-

;; Copyright (C) 2015 - 2026 Paul Landes

;; Author: Paul Landes
;; Maintainer: Paul Landes
;; Keywords: interactive function command compile flexible processes
;; URL: https://github.com/plandes/flex-compile
;; Package-Requires: ((emacs "26.1"))
;; Package-Version: 0

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;; Compiler that exports Markdown to self-contained HTML with
;; [pandoc](https://pandoc.org), which must be installed on the `exec-path'
;; (e.g. `apt install pandoc'), and then shows the output in the browser.
;; The buffer (including unsaved changes) is piped to pandoc as GitHub
;; Flavored Markdown.  Output is styled with the bundled GitHub style sheet
;; unless the `css-file' property overrides it (the empty string disables
;; styling); see `flex-compiler-markdown-export-css'.
;;
;; Rendering is not tied to any particular external program.  To render with
;; another, override the method outside this library.  For example, to use
;; the Python program at `https://github.com/plandes/rend' (installed with
;; `pip install zensols.rend'):
;;
;;     (cl-defmethod flex-compiler-markdown-export-render
;;         ((this markdown-export-flex-compiler) (file-name string))
;;       (shell-command (format "rend show '%s' &" file-name)))

;;; Code:

(require 'browse-url)
(require 'subr-x)
(require 'flex-compile-manage)

(defconst flex-compile-markdown-export--library-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this library and its data files.")

;;; func file compiler
(defclass markdown-export-flex-compiler (conf-file-flex-compiler)
  ((css-file :initarg :css-file
	     :initform nil
	     :type (or null string)
	     :documentation "\
The cascading style sheet embedded in the generated HTML output.  When nil
use the bundled GitHub style sheet (see
`flex-compiler-markdown-export-css'); when the empty string, use no style
sheet.")
   (output-directory :initarg :start-directory
		     :initform nil
		     :type (or null string)
		     :documentation "The output directory.")
   (frame-focus-command
    :initarg :frame-focus-command
    :initform
    "emacsclient -n --eval \"(select-frame-set-input-focus (selected-frame))\"&"
    :type (or null string)
    :documentation "\
The command to refocus the Emacs frame after rendering the output (browser).")
   (frame-focus-delay :initarg :frame-focus-delay
		      :initform 1
		      :type integer
		      :documentation "\
Seconds before refocusing the Emacs frame after rendering the output."))
  :method-invocation-order :c3
  :documentation "\
This compiler exports [Markdown](https://daringfireball.net/projects/markdown)
to HTML with [pandoc](https://pandoc.org) and then shows the output in the
browser.  Only HTML is currently supported.")

(cl-defmethod initialize-instance ((this markdown-export-flex-compiler)
				   &optional slots)
  "Initialize instance THIS with arguments SLOTS."
  (let ((props (list (config-file-prop
		      :object-name 'css-file
		      :prop-entry this
		      :prompt "Cascading style sheet for the output (RET for GitHub default)"
		      :required nil
		      :input-type 'last)
		     (config-directory-prop
		      :object-name 'output-directory
		      :prop-entry this
		      :prompt "Output directory"
		      :input-type 'last)
		     (config-prop
		      :object-name 'frame-focus-command
		      :prop-entry this
		      :prompt "Command to execute to focus Emacs (or RET for None)"
		      :input-type 'last)
		     (config-number-prop
		      :object-name 'frame-focus-delay
		      :prop-entry this
		      :prompt "Number of second to wait to focus Emacs"
		      :input-type 'last))))
    (setq slots (plist-put slots :object-name "markdown-export")
	  slots (plist-put slots :description "Markdown")
	  slots (plist-put slots :validate-modes '(markdown-mode))
	  slots (plist-put slots :props
			   (append (plist-get slots :props) props)))
    (cl-call-next-method this slots)))

(cl-defmethod flex-compiler-load-libraries ((this markdown-export-flex-compiler))
  "Load the `markdown-mode' library for THIS compiler."
  (ignore this)
  (require 'markdown-mode))

(cl-defmethod config-prop-set ((this markdown-export-flex-compiler) prop val)
  "Set property PROP to VAL for THIS compiler."
  ;; when the Markdown file changes, mirror it as the output directory so the
  ;; output lands next to the source unless the user overrides it
  (if (eq (config-prop-name prop) 'config-file)
      (with-slots (output-directory) this
	(config-prop-validate prop val)
	(setq output-directory (file-name-directory val))))
  (cl-call-next-method this prop val))

(cl-defmethod flex-compiler-markdown-export-dest ((this markdown-export-flex-compiler))
  "Return the user desired location of the output file.
THIS is the object instance."
  (with-slots (config-file output-directory) this
    (concat (file-name-as-directory output-directory)
	    (format "%s.html" (file-name-base config-file)))))

(cl-defmethod flex-compiler-markdown-export-title ((this markdown-export-flex-compiler))
  "Return the page title for THIS compiler.
This is the first heading in the configuration file buffer, or the
configuration file base name if there are no headings."
  (with-current-buffer (flex-compiler-conf-file-buffer this)
    (save-excursion
      (goto-char (point-min))
      (if (re-search-forward "^#+\\s-+\\(.+\\)" nil t)
	  (string-trim (match-string-no-properties 1))
	(with-slots (config-file) this (file-name-base config-file))))))

(cl-defmethod flex-compiler-markdown-export-render
    ((this markdown-export-flex-compiler) (file-name string))
  "Render the exported output FILE-NAME for THIS compiler.

The default implementation shows the file in a browser using
`browse-url-of-file', which dispatches on `browse-url-browser-function'.
Override this method outside this library to render the output with another
program."
  (ignore this)
  (message "Showing file %s" file-name)
  (browse-url-of-file file-name))

(cl-defmethod flex-compiler-markdown-export-css ((this markdown-export-flex-compiler))
  "Return the style sheet file embedded in the output of THIS compiler.

When the `css-file' slot is nil return the bundled GitHub style sheet,
`flex-compile-markdown-export.css', which ships with this package; when it is
the empty string return nil for no style sheet.  When the resolved file
doesn't exist warn and return nil rather than failing the compilation."
  (with-slots (css-file) this
    (let ((file (if (null css-file)
		    (expand-file-name "flex-compile-markdown-export.css"
				      flex-compile-markdown-export--library-dir)
		  (unless (string-empty-p css-file)
		    (expand-file-name css-file)))))
      (when (and file (not (file-exists-p file)))
	(warn "CSS file doesn't exist, compiling without it: %s" file)
	(setq file nil))
      file)))

(cl-defmethod flex-compiler-compile ((this markdown-export-flex-compiler))
  "Compile the Markdown file to HTML with pandoc and render the output.

The buffer is piped to pandoc as GitHub Flavored Markdown \\(GFM) and the
HTML output is written to `flex-compiler-markdown-export-dest' as a
standalone document with all resources embedded.

THIS is the object instance."
  (config-prop-entry-set-required this)
  (with-slots (config-file frame-focus-command frame-focus-delay) this
    (let* ((css (flex-compiler-markdown-export-css this))
	   (dst (flex-compiler-markdown-export-dest this))
	   (args
	    (append
	     (list (or (executable-find "pandoc")
		       (error "Pandoc program not found on `exec-path'"))
		   ;; a complete document: the browser opens the output
		   ;; directly, unlike a fragment which needs a wrapper
		   "--from=gfm" "--to=html" "--standalone"
		   ;; the (empty) title suppresses the pandoc header banner
		   "--metadata=title="
		   (format "--metadata=pagetitle=%s"
			   (flex-compiler-markdown-export-title this))
		   ;; resources are resolved relative to the Markdown source
		   (format "--resource-path=%s"
			   (file-name-directory (expand-file-name config-file))))
	     (when css
	       (list (format "--css=%s" css)))
	     (list "--embed-resources" (format "--output=%s" dst)))))
      (with-current-buffer (flex-compiler-conf-file-buffer this)
	(let ((ret (shell-command-on-region
		    (point-min) (point-max)
		    (mapconcat #'shell-quote-argument args " "))))
	  (unless (zerop ret)
	    (error "Pandoc exited with code %s" ret))))
      (message "Exported file to %s" dst)
      ;; render the output in the browser
      (flex-compiler-markdown-export-render this dst)
      (when (and frame-focus-command (not (string-empty-p frame-focus-command)))
	(sit-for frame-focus-delay)
	(with-temp-buffer
	  (shell-command frame-focus-command (current-buffer)))))))

(cl-defmethod flex-compiler-clean ((this markdown-export-flex-compiler)
				   &optional allp)
  "Invoke the clean functionality of THIS compiler.
if ALLP is non-nil, then invoke a more destructive cleaning when supported."
  (ignore allp)
  (config-prop-entry-set-required this)
  (let ((view-file (flex-compiler-markdown-export-dest this)))
    (if (not (file-exists-p view-file))
	(message "File %s doesn't exist" view-file)
      (delete-file view-file t)
      (message "Deleted %s" view-file))))

(flex-compile-manager-register flex-compile-manage-inst
			       (markdown-export-flex-compiler))

(provide 'flex-compile-markdown-export)

;;; flex-compile-markdown-export.el ends here
