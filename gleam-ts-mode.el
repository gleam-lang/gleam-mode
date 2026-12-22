;;; gleam-ts-mode.el --- Major mode for Gleam -*- lexical-binding: t -*-

;; Copyright © 2024 Louis Pilfold <louis@lpil.uk>
;; Author: Jonathan Arnett <jonathan.arnett@protonmail.com>
;;
;; URL: https://github.com/gleam-lang/gleam-mode
;; Keywords: languages gleam
;; Version: 0.1.0
;; SPDX-License-Identifier: Apache-2.0 OR GPL-3.0-or-later
;; Package-Requires: ((emacs "29.1"))

;; This file is NOT part of GNU Emacs.

;; This program is licensed under The Apache License¹, Version 2.0 or,
;; at your option, under the terms of the GNU General Public License²
;; as published by the Free Software Foundation, version 3, or
;; (at your option) any later version.

;; ¹ You may not use this file except in compliance with the License.
;; You may obtain a copy of the License at
;;
;; http://www.apache.org/licenses/LICENSE-2.0
;;
;; Unless required by applicable law or agreed to in writing, software
;; distributed under the License is distributed on an "AS IS" BASIS,
;; WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
;; See the License for the specific language governing permissions and
;; limitations under the License.

;; ² This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this package. If not, see https://www.gnu.org/licenses.

;;; Commentary:

;; Provides syntax highlighting, indentation, and code navigation
;; features for the Gleam programming language.

;;; Code:

(require 'prog-mode)
(require 'treesit)


;;; Customization

(defgroup gleam-ts nil
  "Major mode for editing Gleam."
  :prefix "gleam-ts-"
  :group 'languages)

(defcustom gleam-ts-indent-offset 2
  "Offset used to indent Gleam code."
  :type 'integer
  :safe 'integerp
  :group 'gleam-ts)

(defcustom gleam-ts-gleam-executable "gleam"
  "Name of the gleam cli command with or without absolute path.
Specify the absolute path to gleam if it is not in your PATH."
  :type 'file
  :group 'gleam-ts)

(defcustom gleam-ts-format-on-save nil
  "Activate execution of gleam format on file save when non-nil.
A change to this setting only takes effect on every save."
  :type 'boolean
  :safe #'booleanp
  :group 'gleam-ts)

;;; Tree-sitter font locking

(defface gleam-ts-constructor-face
  '((t (:inherit font-lock-type-face)))
  "Font used for highlighting Gleam type constructors.")

(defface gleam-ts-module-face
  '((t (:inherit font-lock-variable-name-face)))
  "Font used for highlighting Gleam modules.")

(defconst gleam-ts--grammar-revision
  (if (and (treesit-available-p) (< (treesit-library-abi-version) 15))
      "v1.0.0"
    "main")
  "Treesitter grammar (gleam-lang/tree-sitter-gleam repo) revision.")

(add-to-list
 'treesit-language-source-alist
 `(gleam "https://github.com/gleam-lang/tree-sitter-gleam"
	 ,gleam-ts--grammar-revision)
 t)

(defvar gleam-ts--bit-array-identifier
  (if (string-equal gleam-ts--grammar-revision "main")
      'bit_array_segment_option
    'bit_string_segment_option)
  "Symbol for `bit_array' to be compatible with older tree-sitter-gleam.")

(defvar gleam-ts--bit-array-regex
  (if (string-equal gleam-ts--grammar-revision "main")
      "^bit_array$"
    "^bit_string$")
  "Regexp for `bit-array' to be compatible with older tree-sitter-gleam.")

(defconst gleam-ts--grammar-supports-echo-keyword
  (let ((version-p (string-match-p "^v?[0-9]+\\(\\.[0-9]+\\)*$" gleam-ts--grammar-revision)))
    (if version-p
        (let ((version (string-trim-left gleam-ts--grammar-revision "v")))
          (not (version< version "1.1.0")))
      t))
  "Grammar library version supports the `echo' keyword when t.
Does not otherwise.
The grammar library version is held in `gleam-ts--grammar-revision'.")

(defvar gleam-ts--font-lock-settings
  (treesit-font-lock-rules
   :feature 'comment
   :language 'gleam
   '((comment) @font-lock-comment-face)

   :feature 'string
   :language 'gleam
   '((string) @font-lock-string-face)

   :feature 'number
   :language 'gleam
   '((integer) @font-lock-number-face
     (float) @font-lock-number-face)

   :feature 'function-name
   :language 'gleam
   '((unqualified_import (identifier) @font-lock-function-name-face)
     (function
      name: (identifier) @font-lock-function-name-face)
     (external_function
      name: (identifier) @font-lock-function-name-face))

   :feature 'function-use
   :language 'gleam
   '((function_call function: (identifier) @font-lock-function-call-face)
     (function_call
      function: (field_access record: (identifier) field: (label) @font-lock-function-call-face)))

   :feature 'variable-name
   :language 'gleam
   '((identifier) @font-lock-variable-name-face)

   :feature 'constructor
   :language 'gleam
   '((unqualified_import (type_identifier) @gleam-ts-constructor-face)
     (constructor_name) @gleam-ts-constructor-face)

   :feature 'type-name
   :language 'gleam
   '((unqualified_import "type" (type_identifier) @font-lock-type-face)
     (remote_type_identifier) @font-lock-type-face
     (type_identifier) @font-lock-type-face)

   :language 'gleam
   :feature 'type-use
   '(((record name: (constructor_name) @font-lock-type-face))
     ((record_pattern name: (constructor_name) @font-lock-type-face))
     ((data_constructor name: (constructor_name) @font-lock-type-face))
     ((remote_constructor_name name: (constructor_name) @font-lock-type-face))
     ((record_update constructor: (constructor_name) @font-lock-type-face)))

   :feature 'constant-name
   :language 'gleam
   :override t
   '((constant
      name: (identifier) @font-lock-constant-face))

   :feature 'keyword
   :language 'gleam
   (let* ((basic-keywords
           [
            (visibility_modifier)
            (opacity_modifier)
            "as"
            "assert"
            "case"
            "const"
            ;; Deprecated
            "external"
            "fn"
            "if"
            "import"
            "let"
            "panic"
            "todo"
            "type"
            "use"
            ])
          (keywords (if gleam-ts--grammar-supports-echo-keyword
                        (vconcat basic-keywords ["echo"])
                      basic-keywords)))
     (list keywords '@font-lock-keyword-face))

   :feature 'operator
   :language 'gleam
   '((binary_expression operator: _ @font-lock-operator-face)
     (boolean_negation "!" @operator)
     (integer_negation "-" @operator))

   :feature 'property
   :language 'gleam
   '((data_constructor_argument label: (label) @font-lock-property-name-face))

   :feature 'property-use
   :language 'gleam
   '((field_access record: (identifier) field: (label) @font-lock-property-use-face)
     (tuple_access index: (integer) @font-lock-property-use-face))

   :feature 'annotation
   :language 'gleam
   :override t
   '((attribute
      "@" @font-lock-preprocessor-face
      name: (identifier) @font-lock-preprocessor-face))

   :feature 'documentation
   :language 'gleam
   '((module_comment) @font-lock-doc-face
     (statement_comment) @font-lock-doc-face)

   :feature 'module
   :language 'gleam
   :override t
   '((module) @gleam-ts-module-face
     (import alias: (identifier) @gleam-ts-module-face)
     (remote_type_identifier
      module: (identifier) @gleam-ts-module-face))

   :feature 'builtin
   :language 'gleam
   :override t
   ;; HACK: This makes both v1.0.0 and mainline tree-sitter-gleam happy.
   `((,gleam-ts--bit-array-identifier) @font-lock-builtin-face)

   :feature 'bracket
   :language 'gleam
   '([
      "("
      ")"
      "["
      "]"
      "{"
      "}"
      "<<"
      ">>"
      ]
     @font-lock-bracket-face)

   :feature 'delimiter
   :language 'gleam
   '([
      "."
      ","
      ;; Controversial -- maybe some are operators?
      ":"
      "#"
      "="
      "->"
      ".."
      "-"
      "<-"
      ]
     @font-lock-delimiter-face)))

(defvar gleam-ts--indent-rules
  (let ((offset 'gleam-ts-indent-offset))
    `((gleam
       ((node-is "^source_file$") column-0 0)
       ((node-is "^import$") parent-bol 0)
       ;; We should indent any child node of unqualified_imports UNLESS it's `}'
       ((match "^}$" "^unqualified_imports$") parent-bol 0)
       ((parent-is "^unqualified_imports$") parent-bol ,offset)
       ((node-is "^constant$") parent-bol 0)
       ((parent-is "^constant$") parent-bol ,offset)
       ((parent-is "^constant_tuple_type$") parent-bol ,offset)
       ((parent-is "^type_arguments$") parent-bol ,offset)
       ((node-is "^external_type$") parent-bol 0)
       ((parent-is "^external_type$") parent-bol ,offset)
       ((node-is "^external_function$") parent-bol 0)
       ((parent-is "^external_function$") parent-bol ,offset)
       ((node-is "^type_definition$") parent-bol 0)
       ((node-is "^type_alias$") parent-bol 0)
       ((node-is "^attribute$") parent-bol 0)
       ((node-is "^attribute_value$") parent-bol ,offset)
       ((node-is "^module-comment$") parent-bol 0)
       ((node-is "^statement_comment$") parent-bol 0)
       ((node-is "^comment$") parent-bol 0)
       ((node-is "^}$") parent-bol 0)
       ((node-is "^]$") parent-bol 0)
       ((node-is "^)$") parent-bol 0)
       ((node-is "^>>$") parent-bol 0)
       ((node-is "^function$") parent-bol 0)
       ((parent-is "^type_definition$") parent-bol ,offset)
       ((parent-is "^function$") parent-bol ,offset)
       ((parent-is "^anonymous_function$") parent-bol ,offset)
       ((parent-is "^block$") parent-bol ,offset)
       ((parent-is "^function_parameters$") parent-bol ,offset)
       ((parent-is "^function_parameter_types$") parent-bol ,offset)
       ((parent-is "^arguments$") parent-bol ,offset)
       ((parent-is "^case$") parent-bol ,offset)
       ((node-is "^case_clause$") gleam-ts--grand-parent-bol ,offset)
       ((parent-is "^case_clause$") parent-bol ,offset)
       ((parent-is "^record_pattern_arguments$") parent-bol ,offset)
       ((node-is "^|>$") parent-bol gleam-ts--pipe-indent-offset)
       ((parent-is "^binary_expression$") parent-bol ,offset)
       ((parent-is "^todo$") parent-bol ,offset)
       ((parent-is "^panic$") parent-bol ,offset)
       ((parent-is "^tuple$") parent-bol ,offset)
       ((parent-is "^list$") parent-bol ,offset)
       ((parent-is "^let$") parent-bol ,offset)
       ((parent-is "^let_assert$") parent-bol ,offset)
       ((parent-is "^data_constructors$") parent-bol 0)
       ((parent-is "^data_constructor$") parent-bol ,offset)
       ((parent-is "^data_constructor_arguments$") parent-bol ,offset)
       ;; HACK: This makes both v1.0.0 and mainline tree-sitter-gleam happy.
       ((parent-is ,gleam-ts--bit-array-regex) parent-bol ,offset)))))

(defun gleam-ts--grand-parent-bol (_n parent &rest _)
  "Return the beginning of line for the PARENT's parent's parent."
  (save-excursion
    (goto-char (treesit-node-start (treesit-node-parent parent)))
    (back-to-indentation)
    (point)))

(defun gleam-ts--pipe-indent-offset (_n parent &rest _)
  "Return the indentation offset for the given pipeline NODE and its PARENT.

If the pipeline's initial expression is in a multi-element list or a
multi-argument function call, the indentation increases by one level;
otherwise, it aligns with the initial expression."
  (let ((top-level
         (treesit-node-parent
          (treesit-parent-while
           parent
           (lambda (node) (equal (treesit-node-type node) "binary_expression"))))))
    (cond
     ;; Indent if pipeline is within multiple function arguments.
     ((and
       (equal (treesit-node-type top-level) "argument")
       (> (treesit-node-child-count (treesit-node-parent top-level) "argument") 1))
      gleam-ts-indent-offset)

     ;; Indent if pipeline is in a list with multiple elements.
     ((and
       (equal (treesit-node-type top-level) "list")
       (> (treesit-node-child-count top-level "binary_expression") 1))
      gleam-ts-indent-offset)

     ;; Otherwise, align with the initial expression.
     (t 0))))


;;; Public functions

;;;###autoload
(defun gleam-ts-install-grammar ()
  "Install the Gleam tree-sitter grammar."
  (interactive)
  (if (and (treesit-available-p) (boundp 'treesit-language-source-alist))
      (treesit-install-language-grammar 'gleam)
    (display-warning 'treesit "Emacs' treesit package does not appear to be available")))

;;;###autoload
(defun gleam-ts-format ()
  "Format the current buffer using the `gleam format' command."
  (interactive)
  (unless (executable-find gleam-ts-gleam-executable)
    (user-error "gleam executable (%s) not found! Please update `gleam-ts-gleam-executable'"
                gleam-ts-gleam-executable))
  (save-restriction
    (widen)
    (let ((buf (current-buffer))
          (tmpfile (make-nearby-temp-file "gleam-format"))
          (err-buf-name "*Gleam Format Errors*"))
      (unwind-protect
          (progn
            (write-region (point-min) (point-max) tmpfile nil 'silent)
            (pcase-let ((`(,status . ,err-msg)
                         (with-temp-buffer
                           (cons (call-process gleam-ts-gleam-executable nil t nil "format" tmpfile)
                                 (buffer-string)))))
              (if (zerop status)
                  (progn
                    (with-temp-buffer
                      (insert-file-contents tmpfile)
                      (let ((tmpbuf (current-buffer)))
                        (with-current-buffer buf
                          (replace-region-contents
                           (point-min) (point-max)
                           (lambda () tmpbuf)))))
                    (when-let* ((win (get-buffer-window err-buf-name)))
                      (quit-window t win))
                    (message "Formatted!"))
                (with-output-to-temp-buffer err-buf-name
		  (princ err-msg))
                (message "Gleam format failed! Press 'q' in %s to dismiss." err-buf-name))))
        (when (file-exists-p tmpfile)
          (delete-file tmpfile))))))


;;; Private functions
(defun gleam-ts--public (node)
  "Determine whether NODE is public."
  (treesit-filter-child
   node
   (lambda (child) (equal (treesit-node-type child) "visibility_modifier"))))

(defun gleam-ts--private (node)
  "Determine whether NODE is private."
  (not (gleam-ts--public node)))

(defun gleam-ts--opaque (node)
  "Determine whether NODE is opaque."
  (treesit-filter-child
   node
   (lambda (child) (equal (treesit-node-type child) "opacity_modifier"))))

(defun gleam-ts--transparent (node)
  "Determine whether NODE is /not/ opaque (i.e. transparent)."
  (not (gleam-ts--opaque node)))

(defun gleam-ts--external-fun (node)
  "Determine whether function NODE is external."
  (not (treesit-node-child-by-field-name node "body")))

(defun gleam-ts--internal-fun (node)
  "Determine whether function NODE is internal to Gleam."
  (not (gleam-ts--external-fun node)))

(defun gleam-ts--constant-name (node)
  "Retrieve the name from a constant NODE."
  (treesit-node-text (treesit-node-child-by-field-name node "name")))

(defun gleam-ts--function-name (node)
  "Retrieve the name from a function NODE."
  (treesit-node-text (treesit-node-child-by-field-name node "name")))

(defun gleam-ts--type-name (node)
  "Retrieve the name from a type NODE."
  (treesit-node-text
   (car
    (treesit-filter-child
     node
     (lambda (child) (equal (treesit-node-type child) "type_name"))))))

(defun gleam-ts--format-on-save-maybe ()
  "Run gleam format on save if currently requested.
Check the current value of `gleam-ts-format-on-save' and format only when it
currently is non-nil. This extra checking allows the user to dynamically turn
this on and off, regardless of the persistent value of
`gleam-ts-format-on-save' user-option."
  (when gleam-ts-format-on-save
    (gleam-ts-format)))


;;; Compilation
(defconst gleam-ts--compilation-error-regexp
  (eval-when-compile
    (rx bol
	(or "error"
	    (group-n 1 "warning"))
	(* (not "\n")) "\n"
	(+ " ") "┌─ "
	;; hyperlink
	(group-n 2
	  ;; file name
	  (group-n 3 (* (not (in ":\n"))))
	  ;; line number
	  ":" (group-n 4 (+ (in "0-9")))
	  ;; column number
	  ":" (group-n 5 (+ (in "0-9"))))))
  "Regexp matching Gleam compiler warnings and errors.")

(defun gleam-ts--setup-compilation ()
  "Register Gleam compilation error regexp with compile.el."
  (require 'compile)
  (setq compilation-error-regexp-alist-alist
	(assq-delete-all 'gleam compilation-error-regexp-alist-alist))
  (push `(gleam
	  ,gleam-ts--compilation-error-regexp
	  3 4 5 (1 . nil) 2)
	compilation-error-regexp-alist-alist)
  (add-to-list 'compilation-error-regexp-alist 'gleam t))

(defun gleam-ts--ensure-installed ()
  "Make sure the Gleam grammar is installed. On Emacs 31, we can use
`treesit-ensure-installed', which installs the grammar if it isn't
available, according to the value of `treesit-auto-install-grammar'. On
earlier versions, always prompt if the grammar isn't available."
  (if (fboundp 'treesit-ensure-installed)
      (treesit-ensure-installed 'gleam)
    (if (not (treesit-language-available-p 'gleam))
	(when (y-or-n-p "The Gleam tree-sitter grammar is not installed.  Install it now?")
	  (gleam-ts-install-grammar))
      t)))


;;; Major mode definition
;;;###autoload
(define-derived-mode gleam-ts-mode prog-mode "Gleam"
  "Major mode for editing Gleam.

\\<gleam-ts-mode-map>"
  :group 'gleam-ts

  (when (and (gleam-ts--ensure-installed)
	     (treesit-ready-p 'gleam))
    (treesit-parser-create 'gleam)

    (setq-local treesit-font-lock-settings gleam-ts--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment string number function-name variable-name constructor type-name)
                  (constant-name keyword operator property)
                  (annotation documentation module builtin bracket delimiter)
                  (function-use property-use type-use)))

    (setq-local treesit-simple-indent-rules gleam-ts--indent-rules)

    (setq-local treesit-simple-imenu-settings
                '(("Public Functions"           "^function$"       (lambda (fun) (and (gleam-ts--public fun) (gleam-ts--internal-fun fun))) gleam-ts--function-name)
                  ("Public Types"               "^type_definition" (lambda (type) (and (gleam-ts--public type) (gleam-ts--transparent type))) gleam-ts--type-name)
                  ("Public Type Alias"          "^type_alias"      gleam-ts--public  gleam-ts--type-name)
                  ("Public Opaque Types"        "^type_definition" (lambda (type) (and (gleam-ts--public type) (gleam-ts--opaque type))) gleam-ts--type-name)
                  ("Public Constants"           "^constant$"       gleam-ts--public  gleam-ts--constant-name)
                  ("Public External Functions"  "^function$"       (lambda (fun) (and (gleam-ts--public fun) (gleam-ts--external-fun fun))) gleam-ts--function-name)
                  ("Public External Types"      "^external_type"   gleam-ts--public  gleam-ts--type-name)
                  ("Private Functions"          "^function$"       gleam-ts--private gleam-ts--function-name)
                  ("Private Types"              "^type_definition" gleam-ts--private gleam-ts--type-name)
                  ("Private Type Alias"         "^type_alias"      gleam-ts--private gleam-ts--type-name)
                  ("Private Constants"          "^constant$"       gleam-ts--private gleam-ts--constant-name)
                  ("Private External Functions" "^function$"       (lambda (fun) (and (gleam-ts--private fun) (gleam-ts--external-fun fun))) gleam-ts--function-name)
                  ("Private External Types"     "^external_type"   gleam-ts--private gleam-ts--type-name)))

    (setq-local treesit-defun-type-regexp (rx bol (or "type_definition"
                                                      "type_alias"
                                                      "function")
                                              eol))

    (setq-local comment-start "// ")
    (setq-local comment-start-skip (rx "/" (+ "/") (* (syntax whitespace))))
    (setq-local comment-end "")
    (setq-local comment-end-skip
                (rx (* (syntax whitespace))
                    (group (or (syntax comment-end) "\n"))))

    ;; Activate format on save if *currently* requested by customization.
    ;; Always add the hook; the hooked function checks the current value of
    ;; `gleam-ts-format-on-save' to decide whether formatting should be done.
    (add-hook 'before-save-hook #'gleam-ts--format-on-save-maybe nil 'local)

    (setq-local compile-command "gleam ")

    (treesit-major-mode-setup)))


(defvar eglot-server-programs)

;;;###autoload
(with-eval-after-load 'treesit
  (if (treesit-available-p)
      (add-to-list 'auto-mode-alist
		   '("\\.gleam\\'" . gleam-ts-mode))))

(gleam-ts--setup-compilation)

;;;###autoload
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '(gleam-ts-mode . ("gleam" "lsp"))))

(provide 'gleam-ts-mode)
;;; gleam-ts-mode.el ends here
