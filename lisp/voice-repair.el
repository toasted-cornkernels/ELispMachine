;;; voice-repair.el --- Repair dictated text with a local model, change by change -*- lexical-binding: t; -*-

;;; Commentary:

;; Dictation comes out with misheard words, sentences split where you paused,
;; and fixes you said out loud ("delete the last sentence", "replace X with Y
;; everywhere").  `voice-repair' hands the text to a local model (the
;; config's `repair' one, larger than the `chat' one that picks commands, or
;; else that; llama-server, set up by LambdaMachine's voice.nix) with
;; instructions you
;; speak (or type, with C-u), and shows what it would change as a word diff
;; in place: old words struck through, new ones after them, words the model
;; wasn't sure of underlined.  Changes in spacing alone are left out, so line
;; breaks don't drown the real changes.  Nothing changes until accepted:
;;
;;   C-c C-a / C-c C-r   accept / reject the change at or after point
;;   C-c C-n / C-c C-p   next / previous change
;;   C-c C-c / C-c C-k   accept / reject all that's left
;;
;; or by voice ("accept all", "reject this change", "next change"), through
;; `voice-commands'.  The text repaired is the active region, else the last
;; dictation if it's in this buffer, else the paragraph at point.
;;
;; The model runs on the CPU here, so a repair takes some seconds; the text
;; stays editable meanwhile, and if it's edited the repair is dropped.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'voice)

(declare-function voice-intent--ask "voice-intent")
(declare-function voice-intent--llm "voice-intent")

(defface voice-repair-removed
  '((t :inherit diff-refine-removed :strike-through t))
  "Words a repair would remove."
  :group 'voice)

(defface voice-repair-added
  '((t :inherit diff-refine-added))
  "Words a repair would put in."
  :group 'voice)

(defface voice-repair-unsure
  '((t :underline (:style wave :color "orange")))
  "Words the model wasn't sure were said."
  :group 'voice)

(defface voice-repair-pending
  '((t :inherit secondary-selection))
  "Text being repaired."
  :group 'voice)

(defconst voice-repair--prompt
  "You repair dictated text. It came from speech recognition, so it may have
misheard words, missing or wrong punctuation, and sentences split where the
speaker paused. The speaker may also have said editing instructions out loud
inside it, such as \"delete the last sentence\", \"replace X with Y\" or \"make
that a list\": carry those out on the text before them, and leave the
instructions themselves out. Carry out the separate instructions too, if any.
Change nothing else: keep the speaker's own words and word order, don't
rephrase, shorten, summarize or add anything, and keep the language. Keep line
breaks and Org or Markdown markup unless told otherwise. A list you make
has each item on a line of its own.
First list every instruction you will carry out: the separate ones, and the
ones spoken inside the text, which may be in English or in the text's own
language, exactly as said; then write the text with all of them carried out.
Also list the words of your text that you aren't sure the speaker said,
exactly as they appear in it, or none.

Example text: \"I pushed the fix to the main branch. It. Builds now delete the
last sentence. Replace fix with patch everywhere\"
Example answer: {\"instructions\": [\"delete the last sentence\", \"Replace fix with
patch everywhere\"], \"text\": \"I pushed the patch to the main branch.\", \"unsure\": []}")

(defvar voice-repair--target nil
  "The text the instructions being dictated are for: (BUFFER START END).")

(defvar-local voice-repair--hunks nil
  "The changes under review here, in order: plists of :beg and :end (markers
around the old words), :new (the text to put there) and :overlay.")

(defvar-local voice-repair--marks nil
  "Overlays on words the repair keeps but the model doubted.")

(defvar-local voice-repair--pending nil
  "The overlay on text being repaired here, while the model works.")

;;; Word diff

(defun voice-repair--tokens (string &optional offset)
  "STRING's words (runs of non-space) as a vector of (WORD BEG . END), with
positions in STRING plus OFFSET."
  (let ((offset (or offset 0))
        (start 0)
        tokens)
    (while (string-match "[^[:space:]]+" string start)
      (push (cons (match-string 0 string)
                  (cons (+ offset (match-beginning 0)) (+ offset (match-end 0))))
            tokens)
      (setq start (match-end 0)))
    (vconcat (nreverse tokens))))

(defconst voice-repair--max-cells 2000000
  "Larger diffs than this many word pairs become one change.")

(defun voice-repair--runs (old new)
  "The runs where token vectors OLD and NEW differ, by their words, as
\(I0 I1 J0 J1): OLD's tokens I0 to I1 (exclusive) became NEW's J0 to J1."
  (let ((n (length old)) (m (length new)))
    (if (> (* n m) voice-repair--max-cells)
        (and (or (> n 0) (> m 0)) (list (list 0 n 0 m)))
      ;; Longest common subsequence, from the ends.
      (let ((table (make-vector (1+ n) nil)))
        (dotimes (i (1+ n)) (aset table i (make-vector (1+ m) 0)))
        (cl-loop for i from (1- n) downto 0 do
                 (cl-loop for j from (1- m) downto 0 do
                          (aset (aref table i) j
                                (if (equal (car (aref old i)) (car (aref new j)))
                                    (1+ (aref (aref table (1+ i)) (1+ j)))
                                  (max (aref (aref table (1+ i)) j)
                                       (aref (aref table i) (1+ j)))))))
        (let ((i 0) (j 0) (i0 0) (j0 0) runs)
          (cl-flet ((close ()
                      (when (or (< i0 i) (< j0 j))
                        (push (list i0 i j0 j) runs))))
            (while (or (< i n) (< j m))
              (cond
               ((and (< i n) (< j m)
                     (equal (car (aref old i)) (car (aref new j))))
                (close)
                (setq i (1+ i) j (1+ j) i0 i j0 j))
               ((and (< i n)
                     (or (>= j m)
                         (>= (aref (aref table (1+ i)) j)
                             (aref (aref table i) (1+ j)))))
                (setq i (1+ i)))
               (t (setq j (1+ j)))))
            (close))
          (nreverse runs))))))

(defun voice-repair--hunks (old new start end)
  "The changes turning OLD (the text between START and END) into NEW, as
plists of :beg and :end (positions of the old words to replace) and :new."
  (let ((o (voice-repair--tokens old start))
        (n (voice-repair--tokens new)))
    (cl-flet ((obeg (i) (cadr (aref o i))) (oend (i) (cddr (aref o i)))
              (nbeg (j) (cadr (aref n j))) (nend (j) (cddr (aref n j))))
      (mapcar
       (pcase-lambda (`(,i0 ,i1 ,j0 ,j1))
         (cond
          ((and (< i0 i1) (< j0 j1))
           (if (and (> i0 0)
                    (not (equal (substring old (- (oend (1- i0)) start) (- (obeg i0) start))
                                (substring new (nend (1- j0)) (nbeg j0)))))
               ;; The space before them changed too, like "and" becoming a
               ;; new line's "-": take it along.
               (list :beg (oend (1- i0)) :end (oend (1- i1))
                     :new (substring new (nend (1- j0)) (nend (1- j1))))
             (list :beg (obeg i0) :end (oend (1- i1))
                   :new (substring new (nbeg j0) (nend (1- j1))))))
          ;; Words put in: after the word before them, with the space between.
          ((< j0 j1)
           (if (> i0 0)
               (list :beg (oend (1- i0)) :end (oend (1- i0))
                     :new (substring new (nend (1- j0)) (nend (1- j1))))
             (list :beg (if (> (length o) 0) (obeg 0) end)
                   :end (if (> (length o) 0) (obeg 0) end)
                   :new (substring new (nbeg j0)
                                   (if (< j1 (length n)) (nbeg j1) (nend (1- j1)))))))
          ;; Words taken out, with the space before them (or after, first).
          ((> i0 0)
           (list :beg (oend (1- i0)) :end (oend (1- i1)) :new ""))
          (t
           (list :beg (obeg i0)
                 :end (if (< i1 (length o)) (obeg i1) (oend (1- i1)))
                 :new ""))))
       (voice-repair--runs o n)))))

(defun voice-repair--unsure-spans (text unsure)
  "Where TEXT has the words of UNSURE, as (BEG . END) pairs."
  (let (spans)
    (dolist (words unsure)
      (let ((words (string-trim words))
            (start 0))
        (unless (string-empty-p words)
          (while (setq start (string-search words text start))
            (push (cons start (+ start (length words))) spans)
            (setq start (+ start (length words)))))))
    spans))

;;; Review

(defun voice-repair--show (hunk unsure)
  "Put up HUNK's overlay; words of its new text in UNSURE (spans of the new
text, shifted to HUNK's :new) are marked."
  (let* ((ov (make-overlay (plist-get hunk :beg) (plist-get hunk :end) nil t nil))
         (new (copy-sequence (plist-get hunk :new))))
    (add-face-text-property 0 (length new) 'voice-repair-added nil new)
    (pcase-dolist (`(,b . ,e) unsure)
      (let ((b (max 0 b)) (e (min (length new) e)))
        (when (< b e)
          (add-face-text-property b e 'voice-repair-unsure nil new))))
    (overlay-put ov 'face 'voice-repair-removed)
    (overlay-put ov 'after-string new)
    (overlay-put ov 'voice-repair t)
    (overlay-put ov 'help-echo "C-c C-a accept, C-c C-r reject")
    (plist-put hunk :overlay ov)))

(defun voice-repair--header ()
  (format " Voice repair: %d change%s.  C-c C-a/C-c C-r accept/reject this, \
C-c C-n/C-c C-p next/previous, C-c C-c/C-c C-k accept/reject all"
          (length voice-repair--hunks)
          (if (= (length voice-repair--hunks) 1) "" "s")))

(defvar-keymap voice-repair-review-mode-map
  "C-c C-a" #'voice-repair-accept
  "C-c C-r" #'voice-repair-reject
  "C-c C-n" #'voice-repair-next
  "C-c C-p" #'voice-repair-previous
  "C-c C-c" #'voice-repair-accept-all
  "C-c C-k" #'voice-repair-reject-all)

(define-minor-mode voice-repair-review-mode
  "Review the changes a voice repair would make; see `voice-repair'."
  :lighter " Repair"
  (if voice-repair-review-mode
      (setq-local header-line-format '(:eval (voice-repair--header)))
    (kill-local-variable 'header-line-format)
    (dolist (hunk voice-repair--hunks)
      (delete-overlay (plist-get hunk :overlay)))
    (mapc #'delete-overlay voice-repair--marks)
    (setq voice-repair--hunks nil voice-repair--marks nil)))

(defun voice-repair--mark-kept (old start new-tokens spans)
  "Mark the words of OLD (from START) that the repair keeps but doubted:
those whose counterpart in NEW-TOKENS is in one of SPANS."
  (let ((o (voice-repair--tokens old start))
        (i 0) (j 0))
    (dolist (run (append (voice-repair--runs o new-tokens)
                         (list (list (length o) (length o)
                                     (length new-tokens) (length new-tokens)))))
      (while (< i (nth 0 run))
        (let ((nb (cadr (aref new-tokens j)))
              (ne (cddr (aref new-tokens j))))
          (when (seq-some (lambda (s) (and (< (car s) ne) (> (cdr s) nb))) spans)
            (let ((ov (make-overlay (cadr (aref o i)) (cddr (aref o i)))))
              (overlay-put ov 'face 'voice-repair-unsure)
              (push ov voice-repair--marks))))
        (setq i (1+ i) j (1+ j)))
      (setq i (nth 1 run) j (nth 3 run)))))

(defun voice-repair--review (buffer start end old new unsure)
  "Show the changes from OLD (between START and END in BUFFER) to NEW, the
words in UNSURE marked."
  (with-current-buffer buffer
    (let ((spans (voice-repair--unsure-spans new unsure))
          (hunks (voice-repair--hunks old new start end)))
      (if (not hunks)
          (message "Voice: the model changed nothing (but maybe spacing)")
        (voice-repair--mark-kept old start (voice-repair--tokens new) spans)
        (let ((from 0))
          (dolist (hunk hunks)
            ;; Where HUNK's text is in NEW, to shift the doubted spans to it.
            (let ((at (or (string-search (plist-get hunk :new) new from) from)))
              (setq from (+ at (length (plist-get hunk :new))))
              (voice-repair--show hunk (mapcar (lambda (s) (cons (- (car s) at)
                                                                 (- (cdr s) at)))
                                               spans)))
            (plist-put hunk :beg (copy-marker (plist-get hunk :beg)))
            (plist-put hunk :end (copy-marker (plist-get hunk :end) t))))
        (setq voice-repair--hunks hunks)
        (voice-repair-review-mode 1)
        (goto-char (plist-get (car hunks) :beg))
        (message "Voice: %d change%s to review; C-c C-c to accept all"
                 (length hunks) (if (cdr hunks) "s" ""))))))

(defun voice-repair--changes-from (pos)
  "The first change at or after POS, else the last one before."
  (or (seq-find (lambda (h) (>= (plist-get h :end) pos)) voice-repair--hunks)
      (car (last voice-repair--hunks))))

(defun voice-repair--current ()
  (unless voice-repair-review-mode
    (user-error "Voice: no repair to review here"))
  (or (voice-repair--changes-from (point))
      (user-error "Voice: no changes left")))

(defun voice-repair--drop (hunk)
  (delete-overlay (plist-get hunk :overlay))
  (setq voice-repair--hunks (delq hunk voice-repair--hunks))
  (if voice-repair--hunks
      (goto-char (plist-get (voice-repair--changes-from (point)) :beg))
    (voice-repair-review-mode -1)
    (message "Voice: repair reviewed")))

(defun voice-repair--apply (hunk)
  (save-excursion
    (goto-char (plist-get hunk :beg))
    (delete-region (plist-get hunk :beg) (plist-get hunk :end))
    (insert (plist-get hunk :new))))

(defun voice-repair-accept ()
  "Make the change at or after point."
  (interactive)
  (let ((hunk (voice-repair--current)))
    (voice-repair--apply hunk)
    (voice-repair--drop hunk)))

(defun voice-repair-reject ()
  "Leave the text of the change at or after point as it is."
  (interactive)
  (voice-repair--drop (voice-repair--current)))

(defun voice-repair-next ()
  "Go to the next change."
  (interactive)
  (voice-repair--current)
  (let ((next (seq-find (lambda (h) (> (plist-get h :beg) (point)))
                        voice-repair--hunks)))
    (if next (goto-char (plist-get next :beg))
      (message "Voice: no more changes after this"))))

(defun voice-repair-previous ()
  "Go to the previous change."
  (interactive)
  (voice-repair--current)
  (let ((previous (seq-find (lambda (h) (< (plist-get h :beg) (point)))
                            (reverse voice-repair--hunks))))
    (if previous (goto-char (plist-get previous :beg))
      (message "Voice: no changes before this"))))

(defun voice-repair-accept-all ()
  "Make all the changes left, as one step to undo."
  (interactive)
  (voice-repair--current)
  (let ((group (prepare-change-group)))
    (activate-change-group group)
    (unwind-protect
        (dolist (hunk (reverse voice-repair--hunks))
          (voice-repair--apply hunk))
      (undo-amalgamate-change-group group)
      (accept-change-group group)))
  (voice-repair-review-mode -1)
  (message "Voice: repair made"))

(defun voice-repair-reject-all ()
  "Drop all the changes left."
  (interactive)
  (voice-repair--current)
  (voice-repair-review-mode -1)
  (message "Voice: repair dropped"))

;;; Asking the model

(defun voice-repair--unescape (new old)
  "NEW with the line breaks small models write as a literal backslash and n
made real, unless OLD has those too."
  (if (and (stringp new) (not (string-search "\\n" old)))
      (string-replace "\\n" "\n" new)
    new))

(defun voice-repair--bounds ()
  "What to repair: (START . END) of the region, else of the last dictation
if it's in this buffer, else of the paragraph at point."
  (pcase-let ((`(,buffer ,start ,end ,_) voice--last))
    (cond
     ((use-region-p) (cons (region-beginning) (region-end)))
     ((and (eq buffer (current-buffer)) start (marker-position start)
           (< start end))
      (cons (marker-position start) (marker-position end)))
     (t (save-excursion
          (let ((end (progn (forward-paragraph) (skip-chars-backward " \t\n")
                            (point)))
                (start (progn (backward-paragraph) (skip-chars-forward " \t\n")
                              (point))))
            (if (< start end) (cons start end)
              (user-error "Voice: no text here to repair"))))))))

(defun voice-repair--request (buffer start end instructions)
  "Ask the model to repair the text between markers START and END of BUFFER,
following INSTRUCTIONS (a string, maybe empty), then review its changes."
  (require 'voice-intent)
  (let* ((llm (voice-intent--llm (voice--config)))
         ;; The larger model, where voice.nix runs one for this.
         (endpoint (or (alist-get 'repair llm) (alist-get 'chat llm)
                       (user-error "Voice: no local model is set up")))
         (old (with-current-buffer buffer
                (buffer-substring-no-properties start end)))
         (overlay (with-current-buffer buffer
                    (let ((ov (make-overlay start end)))
                      (overlay-put ov 'face 'voice-repair-pending)
                      (setq voice-repair--pending ov)))))
    (message "Voice: repairing %d words%s… (the local model takes a while)"
             (length (voice-repair--tokens old))
             (if (string-empty-p instructions) ""
               (format " to \"%s\"" instructions)))
    (voice-intent--ask
     endpoint voice-repair--prompt
     (concat "Text:\n" old "\n\nInstructions: "
             (if (string-empty-p instructions) "none" instructions))
     ;; Naming the instructions before writing the text makes the model
     ;; carry them out rather than copy the text.
     '((instructions . ((type . "array") (items . ((type . "string")))))
       (text . ((type . "string")))
       (unsure . ((type . "array") (items . ((type . "string"))))))
     (min 3000 (+ 320 (length old)))
     (lambda (answer &optional error)
       (delete-overlay overlay)
       (let ((new (voice-repair--unescape (alist-get 'text answer) old))
             ;; JSON arrays come as vectors.
             (unsure (append (alist-get 'unsure answer) nil)))
         (cond
          ((not (buffer-live-p buffer)))
          ((not (stringp new))
           (message "Voice: the repair failed: %s" (or error "no text came back")))
          ((not (equal old (with-current-buffer buffer
                             (buffer-substring-no-properties start end))))
           (kill-new new)
           (message "Voice: the text changed meanwhile, so the repair was copied"))
          (t
           (with-current-buffer buffer
             (when (eq voice-repair--pending overlay)
               (setq voice-repair--pending nil)))
           (let ((window (get-buffer-window buffer t)))
             (if window
                 (with-selected-window window
                   (voice-repair--review buffer (marker-position start)
                                         (marker-position end) old new
                                         unsure))
               (voice-repair--review buffer (marker-position start)
                                     (marker-position end) old new
                                     unsure))))))))))

(defun voice-repair--heard (instructions _marker _language)
  "Repair `voice-repair--target' following the spoken INSTRUCTIONS."
  (pcase-let ((`(,buffer ,start ,end) voice-repair--target))
    (setq voice-repair--target nil)
    (when (buffer-live-p buffer)
      (voice-repair--request buffer start end instructions))))

;;;###autoload
(defun voice-repair (&optional arg)
  "Repair dictated text with the local model, then review its changes.
Repairs the region, else the last dictation if it's here, else the paragraph
at point.  Say how (\"make it a list\", \"fix the names\"), then this again
to stop; with ARG, type it instead, or nothing to just clean up the
transcription and carry out any instructions said inside the text.  See the
commentary of voice-repair.el for the review keys."
  (interactive "P")
  (cond
   ((and (eq voice--handler #'voice-repair--heard)
         (memq voice--state '(starting listening)))
    (voice--stop (voice--config)))
   (voice--state (user-error "Voice: busy with another recording"))
   (voice-repair-review-mode
    (user-error "Voice: review the repair here first (C-c C-c or C-c C-k)"))
   (voice-repair--pending (user-error "Voice: already repairing here"))
   (t
    (pcase-let ((`(,start . ,end) (voice-repair--bounds)))
      (let ((start (copy-marker start)) (end (copy-marker end t)))
        (deactivate-mark)
        (if arg
            (voice-repair--request
             (current-buffer) start end
             (read-string "Repair how (empty: just clean it up): "))
          (setq voice-repair--target (list (current-buffer) start end))
          (voice--start #'voice-repair--heard 'voice-repair)))))))

(provide 'voice-repair)
;;; voice-repair.el ends here
