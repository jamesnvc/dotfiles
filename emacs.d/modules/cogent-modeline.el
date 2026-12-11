;;; -*- lexical-binding: t -*-

(require 'cogent-evil)

(defvar cogent-line-active-bg "#34495e"
  "Modeline background colour for active window")

(defvar cogent-line-inactive-bg "#bfc4ca"
  "Modeline background colour for inactive window")

(defvar cogent-line-evil-state-colours
  '((cogent-line-evil-normal "chocolate2" "Evil normal state face.")
    (cogent-line-evil-insert "medium sea green" "Evil insert state face.")
    (cogent-line-evil-emacs "DeepSkyBlue3" "Evil emacs state face.")
    (cogent-line-evil-replace "chocolate" "Evil replace state face.")
    (cogent-line-evil-visual "PeachPuff2" "Evil visual state face.")
    (cogent-line-evil-motion "DarkOrchid2" "Evil motion state face.")
    (cogent-line-evil-operator "DarkOrchid2" "Evil operator state face.")
    (cogent-line-unmodified "DarkGoldenrod2" "Unmodified buffer face.")
    (cogent-line-modified "SkyBlue2" "Modified buffer face.")
    (cogent-line-highlight-face "DarkGoldenrod2" "Default highlight face."))
  "Names, initial colours, and docstring for Evil state modeline indicator")

(comment
 (dolist (s cogent-line-evil-state-colours)
   (set-face-attribute (nth 0 s) nil :foreground (nth 1 s)))
 )

(dolist (s cogent-line-evil-state-colours)
  (eval `(defface ,(nth 0 s)
           (list (list t (list :foreground ,(nth 1 s)
                               :overline ,cogent-line-active-bg
                               :family "PragmataPro"
                               :background 'unspecified)))
           ,(nth 2 s)
           :group 'cogent))
  (eval `(defface ,(intern (concat (symbol-name (nth 0 s)) "-inactive"))
           (list (list t (list :foreground ,cogent-line-inactive-bg
                               :overline 'unspecified
                               :family "PragmataPro"
                               :background 'unspecified)))
           ,(nth 2 s)
           :group 'cogent)))

(defvar cogent/evil-state-faces
  '((normal . cogent-line-evil-normal)
    (insert . cogent-line-evil-insert)
    (operator . cogent-line-evil-operator)
    (emacs . cogent-line-evil-emacs)
    (replace . cogent-line-evil-replace)
    (visual . cogent-line-evil-visual)
    (motion . cogent-line-evil-motion)))
(defvar cogent/evil-state-faces-inactive
  '((normal . cogent-line-evil-normal-inactive)
    (insert . cogent-line-evil-insert-inactive)
    (operator . cogent-line-evil-operator-inactive)
    (emacs . cogent-line-evil-emacs-inactive)
    (replace . cogent-line-evil-replace-inactive)
    (visual . cogent-line-evil-visual-inactive)
    (motion . cogent-line-evil-motion-inactive)))

(defun cogent/evil-state-face ()
  (if-let* ((face (and
                   (bound-and-true-p evil-local-mode)
                   (assq evil-state
                         (if (cogent-line-selected-window-active-p)
                             cogent/evil-state-faces
                           cogent/evil-state-faces-inactive)))))
      (cdr face)
    'cogent-line-highlight-face))

(defface cogent-line-modified-face
  `((t (:foreground "#8be9fd" :background unspecified :family "PragmataPro")))
  "Modeline modified-file face"
  :group 'cogent)

(defface cogent-line-modified-face-inactive
  `((t (:foreground "#6272a4" :background unspecified :family "PragmataPro")))
  "Modeline modified-file face for inactive windows"
  :group 'cogent)

(defface cogent-line-read-only-face
  `((t (:foreground "#ff5555" :family "PragmataPro")))
  "Modeline readonly file face.")

(defface cogent-line-read-only-face-inactive
  `((t (:foreground "#aa4949" :family "PragmataPro")))
  "Modeline readonly file face for inactive windows.")

(defface cogent-line-buffer-name-face
  `((t (:inherit 'font-lock-type-face)))
  "Modeline buffer name face")

;; Keep track of selected window, so we can render the modeline differently
(defvar cogent-line-selected-windows (list (cons (selected-frame) (frame-selected-window))))
(defun cogent/set-focused (frame window)
  (setf (alist-get frame cogent-line-selected-windows nil nil #'equal)
        window))
(defun cogent/set-unfocused (frame)
  (setf (alist-get frame cogent-line-selected-windows nil t #'equal) nil))
(defun cogent-line-set-selected-window (&rest _args)
  (let ((cur-win (frame-selected-window)))
    (when (not (minibuffer-window-active-p cur-win))
      (cogent/set-focused (selected-frame) cur-win)
      (force-mode-line-update))))
(defvar cogent-modeline/focus-event-timer nil)
(defun cogent/change-of-focus-function ()
  (dolist (frame (frame-list))
    (pcase (frame-focus-state frame)
      (`t (unless (minibuffer-window-active-p (frame-selected-window frame))
            (cogent/set-focused frame (frame-selected-window frame))))
      (`nil (cogent/set-unfocused frame))))
  (setq cogent-modeline/focus-event-timer nil))
(defun cogent/run-after-focus-change-timer ()
  (unless (timerp cogent-modeline/focus-event-timer)
    (setq cogent-modeline/focus-event-timer
          (run-at-time "0.05 sec" nil #'cogent/change-of-focus-function))))
(add-hook 'window-configuration-change-hook #'cogent-line-set-selected-window)
(add-function :after after-focus-change-function #'cogent/run-after-focus-change-timer)
(advice-add 'handle-switch-frame :after #'cogent-line-set-selected-window)
(add-hook 'window-selection-change-functions #'cogent-line-set-selected-window)
(defun cogent-line-selected-window-active-p ()
  (cl-member (selected-window) (mapcar #'cdr cogent-line-selected-windows) :test #'equal))

(setopt mode-line-right-align-edge 'window)
(setopt mode-line-compact 'long)

(setq-default mode-line-format
              (list

               '(:eval (propertize (if (eq 'emacs evil-state) "  " "  ")
                                   'face (cogent/evil-state-face)))

               " "
               ;; mode-line-misc-info
               ;; '(t erc-modified-channels-object)

               '(:eval (when-let (vc vc-mode)
                         (list " "
                               (propertize (substring vc 5)
                                           'face 'font-lock-comment-face)
                               " ")))

               '(:eval (list
                        ;; the buffer name; the file name as a tool tip
                        " "
                        mode-line-buffer-identification
                        (when (buffer-modified-p)
                          (propertize
                           " "
                           'face (if (cogent-line-selected-window-active-p)
                                     'cogent-line-modified-face
                                   'cogent-line-modified-face-inactive)))
                        (when buffer-read-only
                          (propertize
                           ""
                           'face (if (cogent-line-selected-window-active-p)
                                     'cogent-line-read-only-face
                                   'cogent-line-read-only-face-inactive)))
                        " "))

               ;; relative position in file
               '(:eval (list (nyan-create)))

               '(:propertize "%p" 'face 'font-lock-constant-face)


               ;; spaces to align right
               ;; '(:eval (cogent/mode-line-padding))
               'mode-line-format-right-align

               ;; the current major mode
               '(:propertize " %m " 'face 'font-lock-string-face)
               "🌈"
               ;; minor-mode-alist
               ))

(defface cogent-header-project-name
  '((t :foreground "MediumOrchid"))
  "Face for the project name in header line"
  :group 'cogent)

(defface cogent-header-file-path
  '((t :foreground "HotPink"))
  "Face for the file path in header line"
  :group 'cogent)

(defun cogent/project-relative-path ()
  (if-let* ((proj (project-current)))
      (concat
       (propertize
        (file-name-nondirectory
         (directory-file-name (project-root proj)))
        'face 'cogent-header-project-name)
       ": "
       (if-let* ((this-file (buffer-file-name)))
           (propertize
            (file-relative-name
             this-file
             (project-root (project-current)))
            'face 'cogent-header-file-path)
         (concat "👻" (buffer-name))))
    (propertize
     (or (buffer-file-name) (concat "👻" (buffer-name)))
     'face 'cogent-header-file-path)))

(defun cogent/header--line-format-right-align ()
  "Like `mode--line-format-right-align' but for header-line-format."
  (let* ((rest (cdr (memq 'cogent/header-line-format-right-align
                          header-line-format)))
         (rest-str (format-mode-line `("" ,@rest)))
         (rest-width (progn
                       (add-face-text-property
                        0 (length rest-str)
                        'header-line t rest-str)
                      (string-pixel-width rest-str))))
    (propertize
     " " 'display
     `(space :align-to (- right-margin (,rest-width))))))

(defvar cogent/header-line-format-right-align
  '(:eval (cogent/header--line-format-right-align))
  "Like `mode-line-format-right-align' but for header-line-format.")
;;;###autoload
(put 'cogent/header-line-format-right-align 'risky-local-variable t)

(setq-default header-line-format
              (list
               '(:eval (cogent/project-relative-path))

               'cogent/header-line-format-right-align
               ;; '(:propertize " " 'display `(space :width 5))

               ;; '(t erc-modified-channels-object)
               ;; 'mode-line-misc-info
               '(which-function-mode
                 (which-func-mode
                  ("" which-func-format "")))
               "🧜‍♀️"))

(with-eval-after-load 'org-clock
  (defun cogent/add-org-clock-current-clock-time ()
    "Concatenate `org-mode-line-string' with the current clock's time
    (in addition to the total logbook time for the current task)."
    (when (org-clocking-p)
      (with-current-buffer (marker-buffer org-clock-marker)
        (goto-char org-clock-marker)
        (let ((currently-clocked-time
               (floor (org-time-convert-to-integer
                       (time-since org-clock-start-time))
                      60)))
          (setq org-mode-line-string
                (concat (format "[%s]/"
                                (org-duration-from-minutes currently-clocked-time))
                        org-mode-line-string))))
      (force-mode-line-update)))
  (advice-add 'org-clock-update-mode-line :after
              #'cogent/add-org-clock-current-clock-time))

(setopt tab-bar-format
        '(;;tab-bar-format-history
          tab-bar-format-tabs-groups
          tab-bar-separator
          ;;tab-bar-format-add-tab
          tab-bar-format-align-right
          tab-bar-format-global
          ))

(defun cogent/hide-completions-header-line ()
  (setq header-line-format nil))
(add-hook 'completion-list-mode-hook #'cogent/hide-completions-header-line)

(comment
 (loop for f being the frames
       for w being the windows of f
       do
       (with-current-buffer (window-buffer w)
         (setq mode-line-format (default-value 'mode-line-format))
         (setq header-line-format (default-value 'header-line-format))
         ))

 (format-mode-line (default-value 'header-line-format))
 )

(provide 'cogent-modeline)
