;;; dslide-math.el --- Math-oriented slide actions for dslide -*- lexical-binding: t; -*-

;; Extra slide actions for presenting mathematics with dslide.
;;
;;   dslide-action-latex-preview  render LaTeX fragments on entry, clear on exit
;;   dslide-action-derivation     reveal equations (LaTeX environments) one step at a time
;;   dslide-action-highlight      step through regexp matches, highlighting each in turn
;;   dslide-action-proof          hide proof blocks until requested, one step each
;;
;; Usage: (require 'dslide-math) after dslide, then list the actions in a
;; heading's :DSLIDE_ACTIONS: property (see dslide-math-demo.org).
;;
;; Protocol reminder (dslide's stateful-sequence API):
;;   dslide-begin    entering the slide going forward  -> set initial state
;;   dslide-end      entering the slide going backward -> set fully-revealed state
;;   dslide-forward  / dslide-backward return non-nil when they did a step,
;;                   nil to let dslide move on to the next action / slide
;;   dslide-final    leaving the slide -> clean up

;;; Code:

(require 'dslide)
(require 'org)
(require 'org-element)
(require 'cl-lib)

;;;; Shared helpers ---------------------------------------------------------

(defun dslide-math--bounds (obj)
  "Return (BEG . END) of the section OBJ is acting on."
  (let ((beg (marker-position (oref obj begin))))
    (save-excursion
      (goto-char beg)
      (cons beg (progn (org-end-of-subtree t t) (point))))))

(defun dslide-math--elements (obj types &optional pred)
  "Org elements of TYPES inside OBJ's section, in buffer order.
Optional PRED filters elements."
  (let ((b (dslide-math--bounds obj)))
    (save-restriction
      (narrow-to-region (car b) (cdr b))
      (org-element-map (org-element-parse-buffer) types
        (lambda (e) (when (or (null pred) (funcall pred e)) e))))))

(defun dslide-math--hide (beg end)
  "Hide BEG..END with an overlay; return it."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'invisible t)
    (overlay-put ov 'dslide-math t)
    ov))

(defun dslide-math--element-region (el)
  "Region of EL without its trailing blank lines."
  (cons (org-element-property :begin el)
        (save-excursion
          (goto-char (org-element-property :end el))
          (skip-chars-backward " \t\n")
          (min (org-element-property :end el) (1+ (line-end-position))))))

;;;; Base class: reveal a list of regions one per step ----------------------

(defclass dslide-math-stepper (dslide-action)
  ((overlays :initform nil)
   (index :initform 0
          :documentation "Number of regions currently revealed."))
  "Abstract base: subclasses implement `dslide-math--regions'."
  :abstract t)

(cl-defgeneric dslide-math--regions (obj)
  "List of (BEG . END) regions OBJ reveals in order.")

(defun dslide-math--setup (obj revealed)
  (mapc #'delete-overlay (oref obj overlays))
  (let ((ovs (mapcar (lambda (r) (dslide-math--hide (car r) (cdr r)))
                     (dslide-math--regions obj))))
    (oset obj overlays ovs)
    (oset obj index 0)
    (when revealed
      (dolist (ov ovs) (overlay-put ov 'invisible nil))
      (oset obj index (length ovs)))))

(cl-defmethod dslide-begin ((obj dslide-math-stepper)) (dslide-math--setup obj nil))
(cl-defmethod dslide-end   ((obj dslide-math-stepper)) (dslide-math--setup obj t))

(cl-defmethod dslide-forward ((obj dslide-math-stepper))
  (let ((i (oref obj index)) (ovs (oref obj overlays)))
    (when (< i (length ovs))
      (let ((ov (nth i ovs)))
        (overlay-put ov 'invisible nil)
        (oset obj index (1+ i))
        (overlay-start ov)))))

(cl-defmethod dslide-backward ((obj dslide-math-stepper))
  (let ((i (oref obj index)))
    (when (> i 0)
      (let ((ov (nth (1- i) (oref obj overlays))))
        (overlay-put ov 'invisible t)
        (oset obj index (1- i))
        (overlay-start ov)))))

(cl-defmethod dslide-final ((obj dslide-math-stepper))
  (mapc #'delete-overlay (oref obj overlays))
  (oset obj overlays nil))

;;;; 1. LaTeX preview --------------------------------------------------------

;; Targets the rewritten org-latex-preview (tecosaur/karthink): previews are
;; generated asynchronously and cached, and appearance lives in
;; `org-latex-preview-appearance-options'.  Falls back to classic Org.

(defclass dslide-action-latex-preview (dslide-action)
  ((zoom :initform nil :initarg :zoom
         :documentation "Display-time zoom for previews on this slide
(the :zoom key of `org-latex-preview-appearance-options').")
   (clear :initform t :initarg :clear
          :documentation "Remove preview overlays when leaving the slide.
Cheap to leave on: the new system caches images, so re-entry is instant.")
   (saved-options :initform nil))
  "Render LaTeX fragments in the slide.")

(defun dslide-math--new-preview-p ()
  (or (featurep 'org-latex-preview)
      (boundp 'org-latex-preview-appearance-options)))

(defun dslide-math--preview (obj)
  (let ((b (dslide-math--bounds obj)))
    (if (dslide-math--new-preview-p)
        (progn
          ;; Previews are placed by an async callback, so a `let' binding
          ;; would be gone by then.  Set the option buffer-locally in the
          ;; slide buffer instead, and restore it in `dslide-final'.
          (when-let ((z (oref obj zoom)))
            (oset obj saved-options
                  (list (local-variable-p 'org-latex-preview-appearance-options)
                        org-latex-preview-appearance-options))
            (setq-local org-latex-preview-appearance-options
                        (plist-put (copy-sequence
                                    org-latex-preview-appearance-options)
                                   :zoom z)))
          (cond ((fboundp 'org-latex-preview-region)
                 (org-latex-preview-region (car b) (cdr b)))
                ((fboundp 'org-latex-preview--preview-region)
                 (org-latex-preview--preview-region
                  org-latex-preview-process-default (car b) (cdr b)))
                (t (error "dslide-math: unknown org-latex-preview API"))))
      ;; Classic Org (<= 9.7)
      (if (fboundp 'org--latex-preview-region)
          (org--latex-preview-region (car b) (cdr b))
        (save-excursion
          (goto-char (car b)) (push-mark (cdr b) t t)
          (org-latex-preview)
          (deactivate-mark))))))

(defun dslide-math--clear-preview (obj)
  (let ((b (dslide-math--bounds obj)))
    (if (fboundp 'org-latex-preview-clear-overlays)
        (org-latex-preview-clear-overlays (car b) (cdr b))
      (org-clear-latex-preview (car b) (cdr b)))))

(cl-defmethod dslide-begin ((obj dslide-action-latex-preview)) (dslide-math--preview obj))
(cl-defmethod dslide-end   ((obj dslide-action-latex-preview)) (dslide-math--preview obj))
(cl-defmethod dslide-forward  ((_ dslide-action-latex-preview)) nil)
(cl-defmethod dslide-backward ((_ dslide-action-latex-preview)) nil)
(cl-defmethod dslide-final ((obj dslide-action-latex-preview))
  (when (oref obj clear) (dslide-math--clear-preview obj))
  (when-let ((saved (oref obj saved-options)))
    (if (car saved)
        (setq-local org-latex-preview-appearance-options (cadr saved))
      (kill-local-variable 'org-latex-preview-appearance-options))
    (oset obj saved-options nil)))

;;;; 2. Derivations: reveal equations one at a time --------------------------

(defclass dslide-action-derivation (dslide-math-stepper)
  ((keep-first :initform t :initarg :keep-first
               :documentation "If non-nil, the first equation starts visible.")
   (include-paragraphs :initform nil :initarg :include-paragraphs
                       :documentation "Also step through paragraphs (commentary)."))
  "Reveal each LaTeX environment (and optionally paragraph) on its own step.")

(cl-defmethod dslide-math--regions ((obj dslide-action-derivation))
  (let* ((types (if (oref obj include-paragraphs)
                    '(latex-environment paragraph)
                  '(latex-environment)))
         (els (dslide-math--elements obj types)))
    (mapcar #'dslide-math--element-region
            (if (oref obj keep-first) (cdr els) els))))

;;;; 3. Highlight: walk through regexp matches -------------------------------

(defface dslide-math-highlight
  '((t :inherit highlight :weight bold))
  "Face used by `dslide-action-highlight'.")

(defclass dslide-action-highlight (dslide-action)
  ((regexp :initform "\\\\boxed{[^}]*}" :initarg :regexp
           :documentation "Matches to highlight, one per step.")
   (face :initform 'dslide-math-highlight :initarg :face)
   (cumulative :initform nil :initarg :cumulative
               :documentation "Keep earlier highlights instead of moving.")
   (matches :initform nil)
   (index :initform 0)
   (overlays :initform nil))
  "Highlight successive regexp matches, e.g. terms of an expression.")

(defun dslide-math--hl-setup (obj index)
  (let ((b (dslide-math--bounds obj)) ms)
    (save-excursion
      (goto-char (car b))
      (while (re-search-forward (oref obj regexp) (cdr b) t)
        (push (cons (match-beginning 0) (match-end 0)) ms)))
    (oset obj matches (nreverse ms))
    (dslide-math--hl-show obj (if (eq index 'last) (length (oref obj matches)) index))))

(defun dslide-math--hl-show (obj index)
  (mapc #'delete-overlay (oref obj overlays))
  (oset obj index index)
  (oset obj overlays
        (cl-loop for m in (oref obj matches)
                 for i from 1
                 when (if (oref obj cumulative) (<= i index) (= i index))
                 collect (let ((ov (make-overlay (car m) (cdr m))))
                           (overlay-put ov 'face (oref obj face))
                           (overlay-put ov 'priority 100)
                           ov))))

(cl-defmethod dslide-begin ((obj dslide-action-highlight)) (dslide-math--hl-setup obj 0))
(cl-defmethod dslide-end   ((obj dslide-action-highlight)) (dslide-math--hl-setup obj 'last))
(cl-defmethod dslide-forward ((obj dslide-action-highlight))
  (let ((i (oref obj index)))
    (when (< i (length (oref obj matches)))
      (dslide-math--hl-show obj (1+ i))
      (car (nth i (oref obj matches))))))
(cl-defmethod dslide-backward ((obj dslide-action-highlight))
  (let ((i (oref obj index)))
    (when (> i 0)
      (dslide-math--hl-show obj (1- i))
      (or (car (nth (- i 2) (oref obj matches))) (car (dslide-math--bounds obj))))))
(cl-defmethod dslide-final ((obj dslide-action-highlight))
  (mapc #'delete-overlay (oref obj overlays))
  (oset obj overlays nil))

;;;; 4. Proofs: hide #+begin_proof blocks until a step -----------------------

(defclass dslide-action-proof (dslide-math-stepper)
  ((block-type :initform "proof" :initarg :block-type
               :documentation "Special block name to hide, e.g. \"proof\" or \"solution\"."))
  "Hide special blocks (default #+begin_proof) and reveal them one per step.")

(cl-defmethod dslide-math--regions ((obj dslide-action-proof))
  (let ((type (oref obj block-type)))
    (mapcar #'dslide-math--element-region
            (dslide-math--elements
             obj 'special-block
             (lambda (e) (string-equal-ignore-case
                          (org-element-property :type e) type))))))

(provide 'dslide-math)
;;; dslide-math.el ends here
