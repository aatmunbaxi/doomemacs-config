;;; contrib-dslide.el --- Doom presentation setup for dslide -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; `dslide' counterparts of the `org-tree-slide' helpers of Doom's
;; +present flag (lang/org/autoload/contrib-present.el).  Wire them up with:
;;
;;   (add-hook 'dslide-start-hook   #'+org-dslide-start-h)
;;   (add-hook 'dslide-present-hook #'+org-dslide-start-h)
;;   (add-hook 'dslide-stop-hook    #'+org-dslide-stop-h)
;;   (add-hook 'dslide-narrow-hook  #'+org-dslide-hide-blocks-h)
;;   (add-hook 'dslide-narrow-hook  #'+org-dslide-hide-leading-stars-h)
;;   (add-hook 'dslide-narrow-hook  #'+org-dslide-hide-emphasis-markers-h)
;;   (add-hook 'dslide-narrow-hook  #'+org-dslide-preview-latex-h)
;;   (add-hook 'dslide-narrow-hook  #'+org-dslide-detect-slide-h)
;;
;; Each narrow hook is independent.  If something looks wrong, remove them
;; one at a time.
;;
;; The slide buffer is an indirect clone of the document, which constrains
;; what can be done here:
;;
;; - Text properties are shared with the document.  Anything that works by
;;   fontification or `org-fold' (`+org-pretty-mode', `org-toggle-pretty-
;;   entities', folding) changes the document's own appearance and races
;;   with the document buffer's font-lock.  So hiding uses overlays, which
;;   belong to one buffer.  They are pushed to `dslide-overlays' and dslide
;;   deletes them when the slide changes.
;; - Buffer-local state set in the start hook dies with the slide buffer.
;;   The stop hook runs in the document buffer and only undoes what is not
;;   buffer-local.
;;
;;; Code:

(require 'dslide)
(require 'org)

(defvar +org-present-text-scale 5
  "The `text-scale-amount' for slides.
Doom's +present flag also defines this.")

(defvar +org-dslide--last-wconf nil
  "Window configuration from before the presentation started.")

;;
;;; * Helpers

(defun +org-dslide--cleanup ()
  "Stop the deck when its base buffer is being killed."
  (when (and (bound-and-true-p dslide-mode)
             dslide--deck
             (eq (current-buffer) (oref dslide--deck base-buffer)))
    (with-demoted-errors "dslide cleanup failed: %S"
      (dslide-deck-stop))))

(defun +org-dslide--hide (beg end)
  "Hide BEG to END with an overlay that dslide cleans up."
  (push (dslide-hide-region beg end) dslide-overlays))

;;
;;; * Narrow hooks (run in the slide buffer, restricted to the slide)

(defun +org-dslide-hide-blocks-h ()
  "Hide org #+ constructs."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^[[:space:]]*\\(#\\+\\)\\(\\(?:BEGIN\\|END\\|ATTR\\)[^[:space:]]+\\).*" nil t)
      (+org-dslide--hide (match-beginning 1) (match-end 0)))))

(defun +org-dslide-hide-leading-stars-h ()
  "Hide leading stars in headings."
  (save-excursion
    (goto-char (point-min))
    ;; Require the space so that bold text starting a line is not hit.
    (while (re-search-forward "^\\(\\*+\\)[ \t]" nil t)
      (+org-dslide--hide (match-beginning 1) (match-end 1)))))

(defun +org-dslide-hide-emphasis-markers-h ()
  "Hide the markers of emphasized text, like `org-hide-emphasis-markers'.
This does not use font-lock, which would change the text properties that
the document buffer shares."
  (org-element-map (org-element-parse-buffer)
      '(bold italic underline verbatim code strike-through)
    (lambda (e)
      (let ((beg (org-element-property :begin e))
            (end (- (org-element-property :end e)
                    (org-element-property :post-blank e))))
        (+org-dslide--hide beg (1+ beg))
        (+org-dslide--hide (1- end) end)))))

(defun +org-dslide-preview-latex-h ()
  "Preview the LaTeX fragments of the current slide.
The restriction limits this to the slide.  Existing previews are kept."
  (ignore-errors (org-latex-preview 'buffer)))

(defun +org-dslide-detect-slide-h ()
  "Scale the text according to whether the slide is a title slide."
  ;; The restriction hides parent headings, which inherited tags come from.
  (text-scale-set
   (if (member "title" (org-with-wide-buffer
                        (save-excursion
                          (goto-char (point-min))
                          (org-get-tags))))
       10
     +org-present-text-scale)))

;;
;;; * Start and stop

(defvar cwm-use-vertical-padding)
(defvar cwm-frame-internal-border)
(defvar cwm-left-fringe-ratio)
(defvar cwm-centered-window-width)

(defun +org-dslide-start-h ()
  "Set up the slide buffer and its window for presentation.
For `dslide-start-hook' and `dslide-present-hook', which run in the slide
buffer.  Not for `dslide-develop-hook', as it maximizes the window."
  (setq +org-dslide--last-wconf
        (and dslide--deck (oref dslide--deck window-config)))
  (doom/window-maximize-buffer)
  (when (fboundp 'centered-window-mode)
    (setq-local cwm-use-vertical-padding t)
    (setq-local cwm-frame-internal-border 100)
    (setq-local cwm-left-fringe-ratio -10)
    (setq-local cwm-centered-window-width 300)
    (centered-window-mode +1))
  (mode-line-invisible-mode +1)
  (set-window-fringes nil 0 0)
  (when (bound-and-true-p flyspell-mode)
    (flyspell-mode -1))
  (when-let* ((base (buffer-base-buffer)))
    (with-current-buffer base
      (add-hook 'kill-buffer-hook #'+org-dslide--cleanup nil 'local)))
  (text-scale-set +org-present-text-scale)
  (redraw-display))

(defun +org-dslide-stop-h ()
  "Undo what `+org-dslide-start-h' cannot leave to the dying slide buffer.
For `dslide-stop-hook', which runs in the base buffer.  Text scale, mode
line, and previews lived in the slide buffer and are already gone."
  (remove-hook 'kill-buffer-hook #'+org-dslide--cleanup 'local)
  (when (fboundp 'centered-window-mode)
    (centered-window-mode -1))
  (pcase (type-of fringe-mode)
    ((or 'integer 'symbol) (set-window-fringes nil fringe-mode fringe-mode))
    ('cons (set-window-fringes nil (car fringe-mode) (cdr fringe-mode))))
  ;; The present frame is deleted by dslide, and the saved configuration
  ;; belongs to a different frame.
  (when (and +org-dslide--last-wconf
             (not (bound-and-true-p dslide--present-frame)))
    (ignore-errors (set-window-configuration +org-dslide--last-wconf)))
  (setq +org-dslide--last-wconf nil)
  (redraw-display))

(provide 'contrib-dslide)

;;; contrib-dslide.el ends here
