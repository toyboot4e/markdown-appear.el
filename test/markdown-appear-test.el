;;; markdown-appear-test.el --- Tests of markdown-appear -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'markdown-appear)

(defmacro markdown-appear-test--with (text &rest body)
  "Run BODY in a `markdown-mode' buffer of TEXT with `markdown-appear-mode'."
  (declare (indent 1))
  `(with-temp-buffer
     (markdown-mode)
     (insert ,text)
     (markdown-appear-mode 1)
     (font-lock-ensure)
     ,@body))

(defun markdown-appear-test--hidden-p (string)
  "Whether the first STRING of the buffer hides, as markup does, or shows as something else."
  (save-excursion
    (goto-char (point-min))
    (search-forward string)
    (let ((pos (match-beginning 0)))
      (or (invisible-p pos) (and (get-text-property pos 'display) t)))))

(ert-deftest markdown-appear-test-hides-inline-markup ()
  (markdown-appear-test--with "Some **bold** and `code`\n"
    (should (markdown-appear-test--hidden-p "**"))
    (should (markdown-appear-test--hidden-p "`"))))

(ert-deftest markdown-appear-test-keeps-chosen-markup ()
  (let ((markdown-appear-keep-headings t)
        (markdown-appear-keep-list-markers t)
        (markdown-appear-keep-code-fences t))
    (markdown-appear-test--with "# Head\n\n- item **bold**\n\n```sh\necho\n```\n\n~~~\ntilde\n~~~\n"
      (should-not (markdown-appear-test--hidden-p "#"))
      (should-not (markdown-appear-test--hidden-p "- "))
      (should-not (markdown-appear-test--hidden-p "```"))
      (should-not (markdown-appear-test--hidden-p "~~~"))
      (should (markdown-appear-test--hidden-p "**")))))

(ert-deftest markdown-appear-test-hides-what-is-not-kept ()
  (let ((markdown-appear-keep-headings nil)
        (markdown-appear-keep-list-markers nil)
        (markdown-appear-keep-code-fences nil))
    (markdown-appear-test--with "# Head\n\n- item\n\n```sh\necho\n```\n"
      (should (markdown-appear-test--hidden-p "#"))
      (should (markdown-appear-test--hidden-p "- "))
      (should (markdown-appear-test--hidden-p "```")))))

(ert-deftest markdown-appear-test-shows-markup-at-point ()
  (markdown-appear-test--with "Some **bold** text\n"
    (goto-char (point-min))
    (search-forward "bo")
    (markdown-appear--show-at-point)
    (should-not (markdown-appear-test--hidden-p "**"))
    (goto-char (point-max))
    (markdown-appear--show-at-point)
    (should (markdown-appear-test--hidden-p "**"))))

(ert-deftest markdown-appear-test-restores-markup-when-off ()
  (markdown-appear-test--with "Some **bold** text\n"
    (markdown-appear-mode -1)
    (font-lock-ensure)
    (should-not (markdown-appear-test--hidden-p "**"))))

;;; markdown-appear-test.el ends here
