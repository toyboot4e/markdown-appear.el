;;; markdown-appear.el --- Show hidden Markdown markup at point -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (markdown-mode "2.6"))
;; Keywords: wp, convenience
;; URL: https://github.com/toyboot4e/dotfiles

;;; Commentary:

;; `markdown-appear-mode' hides the markup of a `markdown-mode' buffer and shows that of the element at point, such as
;; **bold**, `code', a link or a heading, as `org-appear' does for Org.  As there, an option for each kind of element
;; sets whether it shows, from `markdown-appear-autoemphasis' to `markdown-appear-autocode-fences'.
;;
;; Headings, list markers and code block fences can keep their markup while the rest hides, as
;; `markdown-appear-keep-headings', `markdown-appear-keep-list-markers' and `markdown-appear-keep-code-fences' set.

;;; Code:

(require 'markdown-mode)

(defgroup markdown-appear nil
  "Show hidden Markdown markup at point."
  :group 'markdown)

(defcustom markdown-appear-keep-headings nil
  "Whether headings keep their # while markup hides."
  :type 'boolean)

(defcustom markdown-appear-keep-list-markers nil
  "Whether list items keep their marker while markup hides, rather than a bullet."
  :type 'boolean)

(defcustom markdown-appear-keep-code-fences nil
  "Whether code blocks keep their fence lines while markup hides."
  :type 'boolean)

(defcustom markdown-appear-autoemphasis t
  "Whether emphasis, code and the other inline elements but links show their markup at point."
  :type 'boolean)

(defcustom markdown-appear-autolinks t
  "Whether links, URLs and footnotes show their markup at point."
  :type 'boolean)

(defcustom markdown-appear-autoheadings t
  "Whether the heading at point shows its markup.
Does not have an effect if `markdown-appear-keep-headings' is non-nil."
  :type 'boolean)

(defcustom markdown-appear-autolist-markers nil
  "Whether the list item on the line at point shows its marker rather than a bullet.
Does not have an effect if `markdown-appear-keep-list-markers' is non-nil."
  :type 'boolean)

(defcustom markdown-appear-autocode-fences nil
  "Whether the code block at point shows its fence lines, which moves the lines below.
Does not have an effect if `markdown-appear-keep-code-fences' is non-nil."
  :type 'boolean)

(defcustom markdown-appear-inline-faces
  '(markdown-markup-face markdown-bold-face markdown-italic-face markdown-strike-through-face
    markdown-inline-code-face markdown-link-face markdown-missing-link-face markdown-url-face
    markdown-plain-url-face markdown-link-title-face markdown-reference-face
    markdown-footnote-marker-face markdown-highlighting-face markdown-line-break-face)
  "The faces of inline elements and of their markup.
The text around point that has one of them, or hidden markup, makes up the element whose markup shows."
  :type '(repeat face))

(defvar markdown-appear-mode)

(defconst markdown-appear--link-faces
  '(markdown-link-face markdown-missing-link-face markdown-url-face markdown-plain-url-face
    markdown-link-title-face markdown-reference-face markdown-footnote-marker-face)
  "The faces that tell a link from the other inline elements.")

(defvar-local markdown-appear--overlays nil
  "The overlays that show the markup of the elements at point.")

(defvar-local markdown-appear--hid-markup nil
  "Whether `markdown-appear-mode' turned on markup hiding, to turn it off again.")

(defun markdown-appear--keep-heading-markup (fn &rest args)
  (if (and markdown-appear-mode markdown-appear-keep-headings)
      (let ((markdown-hide-markup nil))
        (apply fn args))
    (apply fn args)))

(defun markdown-appear--keep-list-markup (fn &rest args)
  (if (and markdown-appear-mode markdown-appear-keep-list-markers)
      (let ((markdown-hide-markup nil))
        (apply fn args))
    (apply fn args)))

(defconst markdown-appear--fence-properties
  '(markdown-gfm-block-begin markdown-gfm-block-end markdown-tilde-fence-begin markdown-tilde-fence-end)
  "The text properties that `markdown-mode' marks the fence lines of code blocks with.")

(defun markdown-appear--show-fences (limit)
  "Show the fence lines from point to LIMIT, which `markdown-mode' hides with the markup.
A font-lock matcher that runs after those of `markdown-mode', and matches nothing."
  (when markdown-appear-keep-code-fences
    (while (< (point) limit)
      (let ((bol (point))
            (eol (line-end-position)))
        (when (seq-some (lambda (prop) (text-property-not-all bol eol prop nil))
                        markdown-appear--fence-properties)
          (remove-list-of-text-properties bol (min (1+ eol) (point-max)) '(invisible))))
      (forward-line 1)))
  nil)

(defun markdown-appear--show-bare-urls (limit)
  "Show the URL of each link from point to LIMIT whose text is empty, as [](URL), which would hide whole.
A font-lock matcher that runs after those of `markdown-mode', and matches nothing."
  (while (re-search-forward markdown-regex-link-inline limit t)
    (when (and (= (match-beginning 3) (match-end 3))
               (match-beginning 6)
               (memq 'markdown-url-face (markdown-appear--faces (match-beginning 6))))
      (remove-list-of-text-properties (match-beginning 6) (match-end 6) '(invisible))))
  nil)

(advice-add 'markdown-fontify-headings :around #'markdown-appear--keep-heading-markup)
(advice-add 'markdown-fontify-list-items :around #'markdown-appear--keep-list-markup)

(defun markdown-appear--inline-p (pos)
  "Whether POS is in an inline element or its markup."
  (let ((faces (markdown-appear--faces pos)))
    ;; A code block hides its fence lines with their line breaks as markup, which would join it to the lines around
    (and (not (memq 'markdown-code-face faces))
         (or (memq 'markdown-markup (ensure-list (get-text-property pos 'invisible)))
             (seq-some (lambda (face) (memq face markdown-appear-inline-faces)) faces)))))

(defun markdown-appear--paragraph ()
  "The start and the end of the paragraph at point, which an inline element cannot leave."
  (cons (save-excursion
          (if (re-search-backward "^[ \t]*$" nil t) (min (point-max) (1+ (match-end 0))) (point-min)))
        (save-excursion
          (forward-line 0)
          (if (re-search-forward "^[ \t]*$" nil t) (match-beginning 0) (point-max)))))

(defun markdown-appear--faces (pos)
  "The faces of the text at POS."
  (ensure-list (get-text-property pos 'face)))

(defun markdown-appear--runs (beg end pred)
  "The regions from BEG to END, (BEG . END) each, whose positions all satisfy PRED."
  (let (runs start)
    (while (< beg end)
      (if (funcall pred beg)
          (setq start (or start beg))
        (when start
          (push (cons start beg) runs)
          (setq start nil)))
      (setq beg (1+ beg)))
    (when start
      (push (cons start end) runs))
    runs))

(defun markdown-appear--inline-element (lo hi)
  "The regions to show for the inline element at point, which lies between LO and HI."
  (when-let* ((pos (cond ((markdown-appear--inline-p (point)) (point))
                         ((and (> (point) lo) (markdown-appear--inline-p (1- (point))))
                          (1- (point))))))
    (let ((beg pos)
          (end (1+ pos)))
      (while (and (> beg lo) (markdown-appear--inline-p (1- beg)))
        (setq beg (1- beg)))
      (while (and (< end hi) (markdown-appear--inline-p end))
        (setq end (1+ end)))
      (when (if (markdown-appear--runs beg end
                                       (lambda (p)
                                         (seq-intersection (markdown-appear--faces p) markdown-appear--link-faces)))
                markdown-appear-autolinks
              markdown-appear-autoemphasis)
        (list (cons beg end))))))

(defun markdown-appear--heading ()
  "The regions to show for the heading at point, which spans two lines if underlined."
  (let ((bol (line-beginning-position)))
    (when (get-text-property bol 'markdown-heading)
      (markdown-appear--runs (previous-single-property-change (1+ bol) 'markdown-heading nil (point-min))
                             (next-single-property-change bol 'markdown-heading nil (point-max))
                             (lambda (p) (equal (get-text-property p 'display) ""))))))

(defun markdown-appear--list-marker ()
  "The regions to show for the list marker on the line at point."
  (markdown-appear--runs (line-beginning-position) (line-end-position)
                         (lambda (p)
                           (and (get-text-property p 'display)
                                (memq 'markdown-list-face (markdown-appear--faces p))))))

(defun markdown-appear--code-fences ()
  "The regions to show for the fence lines of the code block at point."
  (pcase (markdown-get-enclosing-fenced-block-construct (point))
    (`(,beg ,end . ,_)
     (save-excursion
       (list (cons beg (progn (goto-char beg) (line-beginning-position 2)))
             (cons (progn (goto-char end) (line-beginning-position)) (line-beginning-position 2)))))))

(defun markdown-appear--show (regions)
  "Show the markup in REGIONS, and hide that shown before.
Each is (PROPERTY BEG . END), where PROPERTY is the one that hides the markup, `invisible' or `display'."
  (let ((old markdown-appear--overlays))
    (setq markdown-appear--overlays
          (mapcar (pcase-lambda (`(,hiding ,beg . ,end))
                    (let ((overlay (or (pop old) (make-overlay beg end))))
                      (move-overlay overlay beg end)
                      ;; Overlays win over text properties, and this symbol means nothing to either property
                      (dolist (prop '(invisible display))
                        (overlay-put overlay prop (and (eq prop hiding) 'markdown-appear)))
                      overlay))
                  regions))
    (mapc #'delete-overlay old)))

(defun markdown-appear--show-at-point ()
  "Show the markup of the elements at point, and hide that of those shown before.
An inline element may span lines, as a long link does, but not paragraphs."
  (pcase-let ((`(,lo . ,hi) (markdown-appear--paragraph)))
    (when jit-lock-mode
      (jit-lock-fontify-now lo (min (1+ hi) (point-max))))
    (markdown-appear--show
     (append
      (mapcar (apply-partially #'cons 'invisible)
              (append (markdown-appear--inline-element lo hi)
                      (and markdown-appear-autocode-fences (markdown-appear--code-fences))))
      (mapcar (apply-partially #'cons 'display)
              (append (and markdown-appear-autoheadings (markdown-appear--heading))
                      (and markdown-appear-autolist-markers (markdown-appear--list-marker))))))))

(defun markdown-appear--turn-off ()
  (markdown-appear-mode -1))

;;;###autoload
(define-minor-mode markdown-appear-mode
  "Hide Markdown markup, and show that of the element at point."
  :lighter nil
  (cond
   (markdown-appear-mode
    (unless markdown-hide-markup
      (setq markdown-appear--hid-markup t)
      (markdown-toggle-markup-hiding 1))
    (add-hook 'post-command-hook #'markdown-appear--show-at-point nil t)
    ;; The overlay would outlive the variable, which a new major mode resets, and show its markup for good
    (add-hook 'change-major-mode-hook #'markdown-appear--turn-off nil t)
    (font-lock-add-keywords nil '((markdown-appear--show-fences) (markdown-appear--show-bare-urls)) 'append)
    (font-lock-flush))
   (t
    (remove-hook 'post-command-hook #'markdown-appear--show-at-point t)
    (remove-hook 'change-major-mode-hook #'markdown-appear--turn-off t)
    (font-lock-remove-keywords nil '((markdown-appear--show-fences) (markdown-appear--show-bare-urls)))
    (markdown-appear--show nil)
    (if markdown-appear--hid-markup
        (progn
          (setq markdown-appear--hid-markup nil)
          (markdown-toggle-markup-hiding 0))
      (font-lock-flush)))))

(defun markdown-appear-unload-function ()
  "Remove the advices of `markdown-appear'."
  (advice-remove 'markdown-fontify-headings #'markdown-appear--keep-heading-markup)
  (advice-remove 'markdown-fontify-list-items #'markdown-appear--keep-list-markup)
  nil)

(provide 'markdown-appear)

;;; markdown-appear.el ends here
