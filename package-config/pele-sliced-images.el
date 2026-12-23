;; -*- lexical-binding: t; -*-

(require 'pele)
(require 'hl-line)

(defvar-local pele-sliced-images--owners nil)
(defvar-local pele-sliced-images--saved-spacing nil)
(defvar-local pele-sliced-images--saved-cursor nil)
(defvar pele-sliced-images-mode)

(defun pele-sliced-images--highlight-range ()
  "Keep current-line highlighting off the image rows on a closing fence."
  (let ((beg (line-beginning-position))
        (end (line-end-position)))
    (if (and (> end beg) (get-char-property (1- end) 'pele-image-slice))
        (when (= (point) beg) (cons beg (1+ beg)))
      (cons beg (line-beginning-position 2)))))

(defun pele-sliced-images--restore-cursor ()
  "Release the cursor when point leaves a preview."
  (when pele-sliced-images--saved-cursor
    (unless cursor-type
      (setq cursor-type pele-sliced-images--saved-cursor))
    (setq pele-sliced-images--saved-cursor nil)))

(defun pele-sliced-images--update-cursor (window)
  "Keep Emacs from drawing a cursor around an entire image slice."
  (when (eq window (selected-window))
    (if (get-char-property (window-point window) 'pele-image-slice window)
        (when cursor-type
          (setq pele-sliced-images--saved-cursor cursor-type
                cursor-type nil))
      (pele-sliced-images--restore-cursor))))

(defun pele-sliced-images--restore-spacing ()
  "Restore the buffer's previous spacing after the last sliced diagram."
  (when pele-sliced-images--saved-spacing
    (when (equal line-spacing 0)
      (if (car pele-sliced-images--saved-spacing)
          (setq-local line-spacing (cdr pele-sliced-images--saved-spacing))
        (kill-local-variable 'line-spacing)))
    (setq pele-sliced-images--saved-spacing nil)))

(defun pele-sliced-images--clear (owner)
  "Restore the ordinary source and preview for OWNER."
  (when-let* ((job (overlay-get owner 'pele-raster-job)))
    (overlay-put owner 'pele-raster-job nil)
    (when (process-live-p job) (delete-process job)))
  (mapc #'delete-overlay (overlay-get owner 'pele-slices))
  (overlay-put owner 'pele-slices nil)
  (when (overlay-buffer owner)
    (overlay-put owner 'after-string (overlay-get owner 'pele-original)))
  (overlay-put owner 'pele-original nil)
  (setq pele-sliced-images--owners (delq owner pele-sliced-images--owners))
  (unless pele-sliced-images--owners
    (when (eq hl-line-range-function #'pele-sliced-images--highlight-range)
      (kill-local-variable 'hl-line-range-function))
    (remove-hook 'pre-redisplay-functions #'pele-sliced-images--update-cursor t)
    (pele-sliced-images--restore-cursor)
    (pele-sliced-images--restore-spacing)))

(defun pele-sliced-images--attach (owner start end display)
  "Attach a display overlay to OWNER for later cleanup."
  (let ((part (make-overlay start end nil t nil)))
    (overlay-put part 'display display)
    (when (consp display)
      (overlay-put part 'pele-image-slice t))
    (overlay-put owner 'pele-slices (cons part (overlay-get owner 'pele-slices)))))

(defconst pele-sliced-images--raster-scale 2
  "PNG pixels per display pixel for Retina previews.")

(defun pele-sliced-images--rasterize (owner image size)
  "Replace SVG strips with one shared high-resolution PNG displayed at SIZE.
Keep the SVG visible until conversion succeeds.  A redraw invalidates
the job so an older render cannot overwrite a newer diagram."
  (when-let* (((eq (image-property image :type) 'svg))
              ((image-type-available-p 'png))
              (converter (executable-find "rsvg-convert"))
              (data (image-property image :data)))
    (let* ((default-directory temporary-file-directory)
           (chunks nil)
           (job (ignore-errors
                  (make-process
                   :name "pele-raster" :noquery t :connection-type 'pipe
                   :command (list converter
                                  "-w" (number-to-string (* pele-sliced-images--raster-scale (car size)))
                                  "-h" (number-to-string (* pele-sliced-images--raster-scale (cdr size))))
                   :coding '(binary . utf-8-unix)
                   :filter (lambda (_process chunk) (push chunk chunks))
                   :sentinel
                   (lambda (process _event)
                     (pele-sliced-images--finish-raster owner process chunks size))))))
      (when job
        (overlay-put owner 'pele-raster-job job)
        (condition-case nil
            (progn
              (process-send-string job data)
              (process-send-eof job))
          (error (delete-process job)))))))

(defun pele-sliced-images--finish-raster (owner process chunks size)
  "Apply only the current conversion for OWNER."
  (when (and (eq process (overlay-get owner 'pele-raster-job))
             (memq (process-status process) '(exit signal)))
    (overlay-put owner 'pele-raster-job nil)
    (when (and (overlay-buffer owner) (zerop (process-exit-status process)))
      (pele-sliced-images--apply-png owner (apply #'concat (nreverse chunks)) size))))

(defun pele-sliced-images--apply-png (owner data size)
  "Use DATA for OWNER only when it decodes at the expected SIZE."
  (when-let* ((window (get-buffer-window (overlay-buffer owner) t))
              ((string-prefix-p "\x89PNG\r\n\x1a\n" data))
              (png (create-image data 'png t :ascent 'center
                                 :scale (/ 1.0 pele-sliced-images--raster-scale)))
              ((equal size (image-size png t (window-frame window)))))
    (dolist (part (overlay-get owner 'pele-slices))
      (when (overlay-get part 'pele-image-slice)
        (overlay-put part 'display (list (car (overlay-get part 'display)) png))))))

(defun pele-sliced-images--split (owner preview image window)
  "Anchor image rows to the closing delimiter, leaving the source alone."
  (save-excursion
    (goto-char (overlay-end owner))
    (let* ((end (point))
           (start (line-beginning-position))
           (fence (buffer-substring-no-properties start end))
           (size (image-size image t (window-frame window)))
           (height (cdr size))
           ;; Reserve one character for the fence, then two per row.
           (rows (min 4 (/ (1- (length fence)) 2)
                      (/ height (* 2 (default-line-height)))))
           (pos (- end (* 2 rows))))
      (when (and (>= rows 2)
                 (string-match-p "\\`[ \t]*\\(?:#\\+end_src\\|```+\\|~~~+\\)[ \t]*\\'"
                                 (downcase fence)))
        ;; Emacs applies buffer spacing even to newlines in display strings.
        (unless pele-sliced-images--owners
          (unless hl-line-range-function
            (setq-local hl-line-range-function #'pele-sliced-images--highlight-range))
          (add-hook 'pre-redisplay-functions #'pele-sliced-images--update-cursor nil t)
          (setq pele-sliced-images--saved-spacing
                (cons (local-variable-p 'line-spacing) line-spacing))
          (setq-local line-spacing 0))
        (push owner pele-sliced-images--owners)
        (overlay-put owner 'pele-original preview)
        ;; Keep any error message after Pele's image.
        (overlay-put owner 'after-string (substring preview 2))
        (pele-sliced-images--attach owner start pos (buffer-substring start end))
        (dotimes (i rows)
          (let* ((top (/ (* height i) rows))
                 (bottom (/ (* height (1+ i)) rows))
                 (slice (list (list 'slice 0 top 1.0 (- bottom top)) image)))
            (pele-sliced-images--attach owner pos (1+ pos) (copy-sequence "\n"))
            (pele-sliced-images--attach owner (1+ pos) (+ pos 2) slice)
            (setq pos (+ pos 2))))
        (pele-sliced-images--rasterize owner image size)))))

(defun pele-sliced-images--show (owner)
  "Rebuild rows when Pele replaces its preview asynchronously."
  (when-let* ((buffer (overlay-buffer owner)))
    (with-current-buffer buffer
      (when pele-sliced-images-mode
        (let* ((preview (overlay-get owner 'after-string))
               (image (and (stringp preview) (string-prefix-p "\n " preview)
                           (get-text-property 1 'display preview))))
          (when (overlay-get owner 'pele-slices)
            (pele-sliced-images--clear owner)
            (overlay-put owner 'after-string preview))
          (when-let* (((eq (car-safe image) 'image))
                      (window (get-buffer-window buffer t))
                      ((display-images-p (window-frame window))))
            (save-restriction
              (widen)
              (pele-sliced-images--split owner preview image window))))))))

(defun pele-sliced-images--sync ()
  (when pele-sliced-images-mode
    (dolist (owner pele-sliced-images--owners)
      (unless (overlay-buffer owner)
        (pele-sliced-images--clear owner)))
    (dolist (owner (overlays-in (point-min) (point-max)))
      (when (and (overlay-get owner 'pele) (not (overlay-get owner 'pele-slices)))
        (pele-sliced-images--show owner)))))

(defun pele-sliced-images--before-change (beg end)
  "Uncover the original fence before editing it."
  (dolist (owner pele-sliced-images--owners)
    (let ((parts (overlay-get owner 'pele-slices)))
      (when (or (not (overlay-buffer owner))
                (and (<= beg (overlay-end owner))
                     (>= end (overlay-start (car (last parts))))))
        (pele-sliced-images--clear owner)))))

(define-minor-mode pele-sliced-images-mode
  "Display large Pele previews in rows anchored to the closing fence."
  :lighter " Slices"
  (if pele-sliced-images-mode
      (progn
        (add-hook 'before-change-functions #'pele-sliced-images--before-change nil t)
        (pele-sliced-images--sync))
    (remove-hook 'before-change-functions #'pele-sliced-images--before-change t)
    (mapc #'pele-sliced-images--clear pele-sliced-images--owners)))

(defun pele-sliced-images--follow-preview ()
  (pele-sliced-images-mode (if pele-preview-mode 1 -1)))

(advice-add 'pele--show :after #'pele-sliced-images--show '((depth . 50)))
(advice-add 'pele-refresh :after #'pele-sliced-images--sync)
(add-hook 'pele-preview-mode-hook #'pele-sliced-images--follow-preview)

(provide 'pele-sliced-images)
