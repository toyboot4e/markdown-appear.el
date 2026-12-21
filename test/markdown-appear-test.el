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
      (or (invisible-p pos) (not (memq (get-char-property pos 'display) '(nil markdown-appear)))))))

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

(defun markdown-appear-test--nth-hidden-p (string n)
  "Whether the Nth STRING of the buffer hides."
  (save-excursion
    (goto-char (point-min))
    (search-forward string nil nil n)
    (invisible-p (match-beginning 0))))

(ert-deftest markdown-appear-test-element-across-lines ()
  "An element that a line break splits shows all its markup."
  (markdown-appear-test--with "Some **bold\ntext** and [a\nlink](https://example.com)\n"
    (goto-char (point-min))
    (search-forward "bo")
    (markdown-appear--show-at-point)
    (should-not (markdown-appear-test--nth-hidden-p "**" 1))
    (should-not (markdown-appear-test--nth-hidden-p "**" 2))
    (search-forward "[a")
    (markdown-appear--show-at-point)
    (should-not (markdown-appear-test--nth-hidden-p "](" 1))))

(ert-deftest markdown-appear-test-elements-apart ()
  "Elements apart show their markup each on its own, and plain text between them none."
  (markdown-appear-test--with "**one** plain **two**\n**three**\n\n**four**\n"
    (goto-char (point-min))
    (search-forward "on")
    (markdown-appear--show-at-point)
    (should-not (markdown-appear-test--nth-hidden-p "**" 1))
    (should (markdown-appear-test--nth-hidden-p "**" 3))
    (should (markdown-appear-test--nth-hidden-p "**" 5))
    (search-forward "pla")
    (markdown-appear--show-at-point)
    (should (markdown-appear-test--nth-hidden-p "**" 1))
    (should (markdown-appear-test--nth-hidden-p "**" 3))))

(ert-deftest markdown-appear-test-later-paragraph ()
  "An element in a paragraph after a blank line shows its closing markup too."
  (markdown-appear-test--with "First\n\nSome `code` here\n"
    (goto-char (point-min))
    (search-forward "co")
    (markdown-appear--show-at-point)
    (should-not (markdown-appear-test--nth-hidden-p "`" 1))
    (should-not (markdown-appear-test--nth-hidden-p "`" 2))))

(ert-deftest markdown-appear-test-code-block-apart ()
  "The hidden fence lines of a code block join no element, nor the lines around them."
  (markdown-appear-test--with "Text\n```sh\necho\n```\nplain **c**\n"
    (goto-char (point-min))
    (search-forward "echo")
    (goto-char (match-beginning 0))
    (markdown-appear--show-at-point)
    (should (markdown-appear-test--nth-hidden-p "```" 1))
    (search-forward "plain")
    (goto-char (match-beginning 0))
    (markdown-appear--show-at-point)
    (should (markdown-appear-test--nth-hidden-p "```" 2))))

(defun markdown-appear-test--at (string)
  "Move to the end of the first STRING of the buffer, as a command would."
  (goto-char (point-min))
  (search-forward string)
  (markdown-appear--show-at-point))

(ert-deftest markdown-appear-test-heading-at-point ()
  "The heading at point shows its markup, and that of the inline element at point."
  (markdown-appear-test--with "# One ##\n## Two **b**\n\nThree\n===\n\ntext\n"
    (markdown-appear-test--at "One")
    (should-not (markdown-appear-test--hidden-p "# One"))
    (should-not (markdown-appear-test--hidden-p "##\n"))
    (should (markdown-appear-test--hidden-p "## Two"))
    (markdown-appear-test--at "Two")
    (should (markdown-appear-test--hidden-p "# One"))
    (should-not (markdown-appear-test--hidden-p "## Two"))
    (should (markdown-appear-test--hidden-p "**"))
    (markdown-appear-test--at "**b")
    (should-not (markdown-appear-test--hidden-p "## Two"))
    (should-not (markdown-appear-test--hidden-p "**"))
    (markdown-appear-test--at "Three")
    (should-not (markdown-appear-test--hidden-p "==="))
    (markdown-appear-test--at "text")
    (should (markdown-appear-test--hidden-p "==="))))

(ert-deftest markdown-appear-test-list-marker-at-point ()
  (dolist (markdown-appear-autolist-markers '(nil t))
    (markdown-appear-test--with "- one\n- two\n"
      (markdown-appear-test--at "one")
      (should (eq (markdown-appear-test--hidden-p "- one") (not markdown-appear-autolist-markers)))
      (should (markdown-appear-test--hidden-p "- two")))))

(ert-deftest markdown-appear-test-code-fences-at-point ()
  (dolist (markdown-appear-autocode-fences '(nil t))
    (markdown-appear-test--with "text\n\n```sh\necho\n\necho\n```\n\n~~~\ntilde\n~~~\n"
      (markdown-appear-test--at "ech")
      (dolist (n '(1 2))
        (should (eq (markdown-appear-test--nth-hidden-p "```" n) (not markdown-appear-autocode-fences))))
      (should (markdown-appear-test--hidden-p "~~~"))
      (markdown-appear-test--at "text")
      (should (markdown-appear-test--hidden-p "```")))))

(ert-deftest markdown-appear-test-elements-turned-off ()
  "Each kind of element stays hidden at point when its option is off."
  (let ((text "# Head\n\n**bold** and [link](https://example.com)\n"))
    (let ((markdown-appear-autoheadings nil)
          (markdown-appear-autoemphasis nil))
      (markdown-appear-test--with text
        (markdown-appear-test--at "Head")
        (should (markdown-appear-test--hidden-p "#"))
        (markdown-appear-test--at "bold")
        (should (markdown-appear-test--hidden-p "**"))
        (markdown-appear-test--at "link")
        (should-not (markdown-appear-test--hidden-p "["))))
    (let ((markdown-appear-autolinks nil))
      (markdown-appear-test--with text
        (markdown-appear-test--at "link")
        (should (markdown-appear-test--hidden-p "["))
        (markdown-appear-test--at "bold")
        (should-not (markdown-appear-test--hidden-p "**"))))))

(ert-deftest markdown-appear-test-turning-off-drops-overlays ()
  (markdown-appear-test--with "# Head **bold**\n"
    (markdown-appear-test--at "bold")
    (should (overlays-in (point-min) (point-max)))
    (markdown-appear-mode -1)
    (should-not (overlays-in (point-min) (point-max)))))

(ert-deftest markdown-appear-test-major-mode-change ()
  "A change of major mode leaves no markup shown."
  (markdown-appear-test--with "Some **bold** text\n"
    (goto-char (point-min))
    (search-forward "bo")
    (markdown-appear--show-at-point)
    (markdown-mode)
    (should-not (seq-some (lambda (ov) (overlay-get ov 'invisible)) (overlays-in (point-min) (point-max))))))

(ert-deftest markdown-appear-test-shows-url-of-empty-link ()
  (markdown-appear-test--with "a [](https://ex.com) b [t](https://ex.org) c\n"
    (should (markdown-appear-test--hidden-p "[]("))
    (should-not (markdown-appear-test--hidden-p "https://ex.com"))
    (should (markdown-appear-test--hidden-p "https://ex.org"))))

;;; markdown-appear-test.el ends here
