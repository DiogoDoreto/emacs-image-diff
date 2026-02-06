;;; image-diff.el --- Compare differences between images -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Diogo Doreto
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.
;;
;; Author: Diogo Doreto <diogo@doreto.com.br>
;; Version: 0.1.0
;; Keywords: multimedia tools
;; Homepage: https://github.com/DiogoDoreto/emacs-image-diff
;; Package-Requires: ((emacs "25.1"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Compare differences between images with multiple visualization modes:
;;
;; - Side-by-side: Display both images vertically stacked with labels
;; - Toggle: Display one image at a time, press n to switch
;; - Overlay: Display base image faintly with differences highlighted in red
;;
;; Usage:
;;   M-x image-diff RET image1.png RET image2.png RET
;;
;; Or in dired, mark two images and run:
;;   M-x image-diff-dired RET
;;
;; Key bindings in image-diff buffer:
;;   TAB   - Cycle through display modes
;;   n     - Toggle between images (in toggle mode)
;;   q     - Quit and cleanup
;;
;; The overlay mode requires ImageMagick to be installed.
;;
;;; Code:

(require 'image-mode)

;;; Customization

(defgroup image-diff nil
  "Compare differences between images."
  :group 'multimedia
  :prefix "image-diff-")

(defcustom image-diff-default-mode 'side-by-side
  "Default display mode when starting image-diff."
  :type '(choice (const :tag "Side-by-side" side-by-side)
          (const :tag "Toggle" toggle)
          (const :tag "Overlay" overlay))
  :group 'image-diff)

(defcustom image-diff-remember-last-mode t
  "Remember and reuse the last display mode across sessions."
  :type 'boolean
  :group 'image-diff)

(defcustom image-diff-difference-threshold 0
  "Pixel difference threshold (0-100).
A value of 0 means only exact pixel matches are considered identical.
Higher values allow for color variations within the threshold percentage."
  :type 'integer
  :group 'image-diff)

(defcustom image-diff-supported-formats '("png" "jpg" "jpeg")
  "List of supported image file extensions."
  :type '(repeat string)
  :group 'image-diff)

(defcustom image-diff-backend 'imagemagick
  "Backend to use for image comparison.
Currently only ImageMagick is supported."
  :type '(choice (const :tag "ImageMagick" imagemagick))
  :group 'image-diff)

(defcustom image-diff-highlight-color "red"
  "Color to highlight differences in overlay mode."
  :type 'string
  :group 'image-diff)

(defcustom image-diff-base-opacity 0.3
  "Opacity of base image in overlay mode (0.0 to 1.0)."
  :type 'float
  :group 'image-diff)

;;; Internal Variables

(defvar image-diff--state nil
  "Current state of image-diff session.
Plist with keys:
  :image1 - Path to first image
  :image2 - Path to second image
  :mode - Current display mode (side-by-side, toggle, or overlay)
  :toggle-showing - Which image is showing in toggle mode (image1 or image2)
  :temp-files - List of temporary files to clean up")

(defvar image-diff--last-mode nil
  "Last used display mode (for persistence across sessions).")

(defvar image-diff--imagemagick-available nil
  "Cached result of ImageMagick availability check.
Values: t (available), nil (not checked), unavailable (not available).")

;;; Utility Functions

(defun image-diff--check-imagemagick ()
  "Check if ImageMagick is available.
Returns t if available, nil otherwise.  Caches result."
  (when (eq image-diff--imagemagick-available nil)
    (setq image-diff--imagemagick-available
          (if (and (executable-find "convert")
                   (executable-find "compare"))
              t
            'unavailable)))
  (eq image-diff--imagemagick-available t))

(defun image-diff--validate-format (file)
  "Check if FILE has a supported image format.
Returns t if supported, nil otherwise."
  (let ((ext (downcase (or (file-name-extension file) ""))))
    (member ext image-diff-supported-formats)))

(defun image-diff--file-predicate (file)
  "Predicate for `read-file-name' that allows directories and supported images.
Returns t if FILE is a directory or has a supported image format."
  (or (file-directory-p file)
      (image-diff--validate-format file)))

(defun image-diff--get-image-dimensions (image)
  "Get dimensions of IMAGE file using ImageMagick.
Returns a cons cell (WIDTH . HEIGHT), or nil on error."
  (when (image-diff--check-imagemagick)
    (let* ((output (shell-command-to-string
                    (format "identify -format '%%w %%h' %s 2>/dev/null"
                            (shell-quote-argument image))))
           (dims (split-string (string-trim output))))
      (when (= (length dims) 2)
        (cons (string-to-number (car dims))
              (string-to-number (cadr dims)))))))

(defun image-diff--validate-images (image1 image2)
  "Validate IMAGE1 and IMAGE2.
Checks that files exist, have supported formats, and warns if dimensions differ.
Returns t if valid, signals error otherwise."
  (unless (file-readable-p image1)
    (error "Cannot read image file: %s" image1))
  (unless (file-readable-p image2)
    (error "Cannot read image file: %s" image2))
  (unless (image-diff--validate-format image1)
    (error "Unsupported image format: %s" image1))
  (unless (image-diff--validate-format image2)
    (error "Unsupported image format: %s" image2))
  ;; Warn if dimensions differ
  (when (image-diff--check-imagemagick)
    (let ((dims1 (image-diff--get-image-dimensions image1))
          (dims2 (image-diff--get-image-dimensions image2)))
      (when (and dims1 dims2 (not (equal dims1 dims2)))
        (message "Warning: Images have different dimensions: %dx%d vs %dx%d"
                 (car dims1) (cdr dims1) (car dims2) (cdr dims2)))))
  t)

(defun image-diff--add-temp-file (file)
  "Add FILE to the list of temporary files to clean up."
  (push file (plist-get image-diff--state :temp-files)))

(defun image-diff--cleanup-temp-files ()
  "Delete all temporary files created during this session."
  (when image-diff--state
    (dolist (file (plist-get image-diff--state :temp-files))
      (when (and file (file-exists-p file))
        (ignore-errors (delete-file file))))))

;;; Backend Interface

(defun image-diff--compare-images (image1 image2)
  "Compare IMAGE1 and IMAGE2 using the configured backend.
Returns path to a difference image, or nil on error."
  (pcase image-diff-backend
    ('imagemagick (image-diff--compare-imagemagick image1 image2))
    (_ (error "Unsupported backend: %s" image-diff-backend))))

(defun image-diff--compare-imagemagick (image1 image2)
  "Use ImageMagick to compare IMAGE1 and IMAGE2.
Returns path to a temporary difference image file."
  (unless (image-diff--check-imagemagick)
    (error "ImageMagick is not available"))
  (let* ((temp-file (make-temp-file "image-diff-" nil ".png"))
         (fuzz-arg (if (> image-diff-difference-threshold 0)
                       (format "-fuzz %d%%" image-diff-difference-threshold)
                     ""))
         (cmd (format "compare %s -highlight-color %s %s %s %s 2>/dev/null"
                      fuzz-arg
                      (shell-quote-argument image-diff-highlight-color)
                      (shell-quote-argument image1)
                      (shell-quote-argument image2)
                      (shell-quote-argument temp-file))))
    (shell-command cmd)
    (if (file-exists-p temp-file)
        (progn
          (image-diff--add-temp-file temp-file)
          temp-file)
      nil)))

(defun image-diff--create-overlay-image (image1 image2)
  "Create an overlay image showing IMAGE1 faintly with differences highlighted.
Returns path to temporary composite image file."
  (unless (image-diff--check-imagemagick)
    (error "ImageMagick is not available"))
  (let* ((base-temp (make-temp-file "image-diff-base-" nil ".png"))
         (diff-temp (image-diff--compare-imagemagick image1 image2))
         (overlay-temp (make-temp-file "image-diff-overlay-" nil ".png"))
         (opacity-percent (floor (* image-diff-base-opacity 100))))
    ;; Create semi-transparent base image
    (shell-command
     (format "convert %s -alpha set -channel A -evaluate multiply %.2f +channel %s"
             (shell-quote-argument image1)
             image-diff-base-opacity
             (shell-quote-argument base-temp)))
    (image-diff--add-temp-file base-temp)
    ;; Composite base and difference images
    (when (and (file-exists-p base-temp) (file-exists-p diff-temp))
      (shell-command
       (format "convert %s %s -composite %s"
               (shell-quote-argument base-temp)
               (shell-quote-argument diff-temp)
               (shell-quote-argument overlay-temp)))
      (when (file-exists-p overlay-temp)
        (image-diff--add-temp-file overlay-temp)
        overlay-temp))))

;;; Display Functions

(defun image-diff--get-buffer-name (image1 image2)
  "Generate buffer name for comparing IMAGE1 and IMAGE2."
  (format "*image-diff: %s vs %s*"
          (file-name-nondirectory image1)
          (file-name-nondirectory image2)))

(defun image-diff--display-side-by-side ()
  "Display both images vertically stacked with labels."
  (let ((image1 (plist-get image-diff--state :image1))
        (image2 (plist-get image-diff--state :image2))
        (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "=== Image 1: %s ===\n\n"
                                (file-name-nondirectory image1))
                        'face 'bold))
    (insert-image (create-image image1))
    (insert "\n\n")
    (insert (propertize (format "=== Image 2: %s ===\n\n"
                                (file-name-nondirectory image2))
                        'face 'bold))
    (insert-image (create-image image2))
    (insert "\n")
    (goto-char (point-min))))

(defun image-diff--display-toggle ()
  "Display single image based on toggle state."
  (let* ((showing (plist-get image-diff--state :toggle-showing))
         (image (if (eq showing 'image1)
                    (plist-get image-diff--state :image1)
                  (plist-get image-diff--state :image2)))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize (format "Currently showing: %s (press n to toggle)\n\n"
                                (file-name-nondirectory image))
                        'face 'bold))
    (insert-image (create-image image))
    (insert "\n")
    (goto-char (point-min))))

(defun image-diff--display-overlay ()
  "Display overlay with differences highlighted."
  (let ((image1 (plist-get image-diff--state :image1))
        (image2 (plist-get image-diff--state :image2))
        (inhibit-read-only t))
    (if (not (image-diff--check-imagemagick))
        (progn
          (erase-buffer)
          (insert (propertize "Overlay mode requires ImageMagick\n\n"
                              'face 'error))
          (insert "ImageMagick (convert and compare commands) is not available.\n")
          (insert "Please install ImageMagick to use overlay mode.\n\n")
          (insert "Press TAB to switch to another mode."))
      (erase-buffer)
      (insert (propertize "Overlay: differences highlighted in red\n\n"
                          'face 'bold))
      (let ((overlay-image (image-diff--create-overlay-image image1 image2)))
        (if overlay-image
            (progn
              (insert-image (create-image overlay-image))
              (insert "\n"))
          (insert (propertize "Error creating overlay image\n"
                              'face 'error)))))
    (goto-char (point-min))))

(defun image-diff--display ()
  "Display images according to current mode."
  (let ((mode (plist-get image-diff--state :mode)))
    (pcase mode
      ('side-by-side (image-diff--display-side-by-side))
      ('toggle (image-diff--display-toggle))
      ('overlay (image-diff--display-overlay))
      (_ (error "Unknown display mode: %s" mode)))))

;;; Interactive Commands

(defun image-diff-cycle-mode ()
  "Cycle through display modes: side-by-side -> toggle -> overlay -> side-by-side."
  (interactive)
  (unless image-diff--state
    (error "No active image-diff session"))
  (let* ((current-mode (plist-get image-diff--state :mode))
         (next-mode (pcase current-mode
                      ('side-by-side 'toggle)
                      ('toggle 'overlay)
                      ('overlay 'side-by-side)
                      (_ 'side-by-side))))
    (plist-put image-diff--state :mode next-mode)
    (when image-diff-remember-last-mode
      (setq image-diff--last-mode next-mode))
    (image-diff--display)
    (message "Display mode: %s" next-mode)))

(defun image-diff-toggle-image ()
  "Toggle between image1 and image2 in toggle mode."
  (interactive)
  (unless image-diff--state
    (error "No active image-diff session"))
  (let ((current-mode (plist-get image-diff--state :mode)))
    (if (eq current-mode 'toggle)
        (let ((showing (plist-get image-diff--state :toggle-showing)))
          (plist-put image-diff--state :toggle-showing
                     (if (eq showing 'image1) 'image2 'image1))
          (image-diff--display))
      (message "Toggle is only available in toggle mode (press TAB to switch modes)"))))

(defun image-diff-quit ()
  "Quit image-diff, kill buffer, and cleanup temporary files."
  (interactive)
  (image-diff--cleanup-temp-files)
  (setq image-diff--state nil)
  (quit-window t))

;;; Mode Definition

(defvar image-diff-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB") 'image-diff-cycle-mode)
    (define-key map (kbd "n") 'image-diff-toggle-image)
    (define-key map (kbd "q") 'image-diff-quit)
    map)
  "Keymap for `image-diff-mode'.")

(define-derived-mode image-diff-mode special-mode "Image-Diff"
  "Major mode for comparing images.

\\{image-diff-mode-map}"
  (setq buffer-read-only t)
  (setq truncate-lines t))

;; Evil mode support
(with-eval-after-load 'evil
  (evil-set-initial-state 'image-diff-mode 'normal)
  (evil-define-key 'normal image-diff-mode-map
    (kbd "TAB") 'image-diff-cycle-mode
    (kbd "n") 'image-diff-toggle-image
    (kbd "q") 'image-diff-quit))

;;; Main Entry Point

;;;###autoload
(defun image-diff (image1 image2)
  "Compare IMAGE1 and IMAGE2 with interactive visualization modes.

This command creates a buffer showing the two images with one of three
display modes:
  - Side-by-side: Both images displayed vertically with labels
  - Toggle: One image at a time, press n to switch
  - Overlay: Base image (faint) with differences highlighted in red

Press TAB to cycle through display modes.
Press n to toggle images (in toggle mode).
Press q to quit.

The initial display mode is determined by `image-diff-default-mode'
or the last used mode if `image-diff-remember-last-mode' is non-nil."
  (interactive
   (list (read-file-name "First image: " nil nil t nil
                         #'image-diff--file-predicate)
         (read-file-name "Second image: " nil nil t nil
                         #'image-diff--file-predicate)))
  ;; Validate images
  (image-diff--validate-images image1 image2)
  ;; Determine initial mode
  (let ((initial-mode (if (and image-diff-remember-last-mode
                               image-diff--last-mode)
                          image-diff--last-mode
                        image-diff-default-mode)))
    ;; Initialize state
    (setq image-diff--state
          (list :image1 (expand-file-name image1)
                :image2 (expand-file-name image2)
                :mode initial-mode
                :toggle-showing 'image1
                :temp-files nil))
    ;; Create and display buffer
    (let ((buffer-name (image-diff--get-buffer-name image1 image2)))
      (with-current-buffer (get-buffer-create buffer-name)
        (image-diff-mode)
        (image-diff--display)
        (switch-to-buffer (current-buffer))))))

;;;###autoload
(defun image-diff-dired ()
  "Compare two marked images in dired.
Requires exactly two files to be marked."
  (interactive)
  (unless (derived-mode-p 'dired-mode)
    (error "This command must be run from a dired buffer"))
  (let ((marked-files (dired-get-marked-files)))
    (unless (= (length marked-files) 2)
      (error "Please mark exactly 2 image files (currently marked: %d)"
             (length marked-files)))
    (let ((image1 (car marked-files))
          (image2 (cadr marked-files)))
      (unless (and (image-diff--validate-format image1)
                   (image-diff--validate-format image2))
        (error "Both marked files must be supported image formats"))
      (image-diff image1 image2))))

(provide 'image-diff)
;;; image-diff.el ends here
