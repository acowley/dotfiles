;;; claude-mcp-tools.el --- MCP tools for Claude Code -*- lexical-binding: t -*-

;; --- emacsclient access shim ----------------------------------------------
;; Makes the existing tool functions callable over `emacsclient --eval'.
;;
;; Each tool body runs inside
;;   (claude-code-ide-mcp-server-with-session-context nil ...)
;; which errors with "No session context found" when there is no live MCP
;; request (i.e. when called from emacsclient). That macro's only runtime
;; dependency is `claude-code-ide-mcp-server-get-session-context', so we
;; advise it to supply a fallback context when none exists.

(defvar cet-cli-directory nil
  "Fallback session project directory for emacsclient/CLI calls.
Bound per-call by the wrapper script; nil during real MCP use.")

(with-eval-after-load 'claude-code-ide-mcp-server
  (defun cet--fallback-session-context (orig &rest args)
    "Real session context if one is bound during a request; otherwise the
registered session whose project directory contains `cet-cli-directory';
otherwise a synthetic context built from `cet-cli-directory'."
    (or (apply orig args)
        (when cet-cli-directory
          (let (best)
            (maphash (lambda (_id ctx)
                       (let ((dir (plist-get ctx :project-dir)))
                         (when (and dir (file-in-directory-p cet-cli-directory dir))
                           (setq best ctx))))
                     claude-code-ide-mcp-server--sessions)
            (or best (list :project-dir cet-cli-directory :buffer nil))))))
  (advice-add 'claude-code-ide-mcp-server-get-session-context
              :around #'cet--fallback-session-context))

(defun cet-eval-to-file (out-file form)
  "Eval FORM and write its string result to OUT-FILE. Used by the CLI wrapper.
Errors are caught and written as text so the caller always gets output."
  (let ((result (condition-case err (eval form t)
                  (error (format "Error: %s" (error-message-string err))))))
    (with-temp-file out-file
      (insert (if (stringp result) result (format "%S" result))))
    nil))

;; ---------------------------------------------------------------------------

;;; Image Viewer for Claude Code IDE

;; State for tracking images
(defvar my-claude-image-list nil
  "List of image filepaths currently being viewed.")

(defvar my-claude-image-index 0
  "Current index in `my-claude-image-list'.")

(defvar my-claude-image-buffer-name "*claude-images*"
  "Buffer name for displaying images.")

(defun my-claude-image--display-current ()
  "Display the current image from the list without stealing focus."
  (when (and my-claude-image-list
             (>= my-claude-image-index 0)
             (< my-claude-image-index (length my-claude-image-list)))
    (let* ((filepath (nth my-claude-image-index my-claude-image-list))
           (buf (get-buffer my-claude-image-buffer-name)))
      (unless buf
        (setq buf (get-buffer-create my-claude-image-buffer-name))
        (with-current-buffer buf
          (setq buffer-save-without-query t)))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (setq buffer-file-name filepath)
          (insert-file-contents filepath)
          (image-mode)
          (setq header-line-format
                (format " Image %d/%d: %s"
                        (1+ my-claude-image-index)
                        (length my-claude-image-list)
                        (file-name-nondirectory filepath)))
          ;; These must come AFTER image-mode and other setup
          (set-visited-file-modtime)
          (set-buffer-modified-p nil)
          ;; Revert silently without prompting
          (setq-local auto-revert-verbose nil)
          (setq-local revert-buffer-in-progress-p nil)
          (auto-revert-mode 1))
        ;; Critical: set up revert to not prompt
        (setq-local revert-without-query '(".*"))
        (setq-local buffer-stale-function (lambda (&rest _) nil))
        (set-visited-file-modtime)
        (set-buffer-modified-p nil)
        (setq buffer-read-only t)
        ;; Use auto-revert without prompting
        (setq-local auto-revert-verbose nil)
        (auto-revert-mode 1))
      (unless (get-buffer-window buf)
        (display-buffer buf '(nil (inhibit-same-window . t))))
      (format "Displaying image %d/%d: %s"
              (1+ my-claude-image-index)
              (length my-claude-image-list)
              filepath))))

(defun my-claude-open-image (filepath)
  "Open a single image, replacing the current list."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (file-exists-p full-path)
          (progn
            (setq my-claude-image-list (list full-path))
            (setq my-claude-image-index 0)
            (my-claude-image--display-current))
        (format "Error: File not found: %s" full-path)))))

(defun my-claude-open-images (filepaths)
  "Open multiple images for cycling through.
FILEPATHS should be a list of paths."
  (claude-code-ide-mcp-server-with-session-context nil
    (let* ((paths (if (stringp filepaths)
                      (json-parse-string filepaths :array-type 'list)
                    filepaths))
           (full-paths (mapcar (lambda (p) (expand-file-name p default-directory)) paths))
           (existing (seq-filter #'file-exists-p full-paths))
           (missing (seq-remove #'file-exists-p full-paths)))
      (if existing
          (progn
            (setq my-claude-image-list existing)
            (setq my-claude-image-index 0)
            (let ((result (my-claude-image--display-current)))
              (if missing
                  (format "%s\nWarning: %d file(s) not found: %s"
                          result (length missing) (string-join missing ", "))
                result)))
        (format "Error: No valid files found. Missing: %s" (string-join missing ", "))))))

(defun my-claude-next-image ()
  "Show the next image in the list."
  (interactive)
  (if (null my-claude-image-list)
      "No images loaded"
    (setq my-claude-image-index
          (mod (1+ my-claude-image-index) (length my-claude-image-list)))
    (my-claude-image--display-current)))

(defun my-claude-previous-image ()
  "Show the previous image in the list."
  (interactive)
  (if (null my-claude-image-list)
      "No images loaded"
    (setq my-claude-image-index
          (mod (1- my-claude-image-index) (length my-claude-image-list)))
    (my-claude-image--display-current)))

(defun my-claude-goto-image (index)
  "Jump to a specific image by INDEX (1-based)."
  (if (null my-claude-image-list)
      "No images loaded"
    (let ((idx (1- index)))             ; Convert to 0-based
      (if (and (>= idx 0) (< idx (length my-claude-image-list)))
          (progn
            (setq my-claude-image-index idx)
            (my-claude-image--display-current))
        (format "Error: Index %d out of range (1-%d)"
                index (length my-claude-image-list))))))

(defun my-claude-list-images ()
  "Return a list of currently loaded images."
  (if (null my-claude-image-list)
      "No images loaded"
    (format "Loaded %d images (currently showing #%d):\n%s"
            (length my-claude-image-list)
            (1+ my-claude-image-index)
            (string-join
             (cl-loop for path in my-claude-image-list
                      for i from 1
                      collect (format "  %d. %s%s"
                                      i
                                      (file-name-nondirectory path)
                                      (if (= i (1+ my-claude-image-index)) " <-- current" "")))
             "\n"))))

;; Register image tools with Claude Code
(claude-code-ide-make-tool
 :function #'my-claude-open-image
 :name "open_image"
 :description "Open a single image file in Emacs. Replaces any previously loaded images."
 :args '((:name "filepath"
                :type string
                :description "Path to the image file (absolute or relative to project)")))

(claude-code-ide-make-tool
 :function #'my-claude-open-images
 :name "open_images"
 :description "Open multiple images for cycling through. Pass a JSON array of paths."
 :args '((:name "filepaths"
                :type string
                :description "JSON array of image paths, e.g. [\"img1.png\", \"img2.png\"]")))

(claude-code-ide-make-tool
 :function #'my-claude-next-image
 :name "next_image"
 :description "Show the next image in the loaded image list."
 :args '())

(claude-code-ide-make-tool
 :function #'my-claude-previous-image
 :name "previous_image"
 :description "Show the previous image in the loaded image list."
 :args '())

(claude-code-ide-make-tool
 :function #'my-claude-goto-image
 :name "goto_image"
 :description "Jump to a specific image by its number (1-based index)."
 :args '((:name "index"
                :type integer
                :description "Image number to display (1-based)")))

(claude-code-ide-make-tool
 :function #'my-claude-list-images
 :name "list_images"
 :description "List all currently loaded images and which one is being displayed."
 :args '())

;; Keybindings for manual cycling (optional)
(defvar my-claude-image-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'my-claude-next-image)
    (define-key map (kbd "p") #'my-claude-previous-image)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for claude image viewer.")

;; Apply keymap to the image buffer
(add-hook 'image-mode-hook
          (lambda ()
            (when (string= (buffer-name) my-claude-image-buffer-name)
              (use-local-map (make-composed-keymap
                              my-claude-image-mode-map
                              image-mode-map)))))
;;; MCP Tool to load and highlight a range from a file
(require 'pulse)

(defun my-claude-pulse-region (filepath start-line end-line)
  "Open FILEPATH and briefly pulse lines START-LINE to END-LINE."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (let ((buf (find-file-noselect full-path)))
          ;; Display without selecting
          (unless (get-buffer-window buf)
            (display-buffer buf '(nil (inhibit-same-window . t))))
          ;; Do the pulsing in the buffer
          (with-current-buffer buf
            (goto-char (point-min))
            (forward-line (1- start-line))
            (let ((start-pos (point)))
              (forward-line (- end-line start-line -1))
              (let ((end-pos (point)))
                (pulse-momentary-highlight-region start-pos end-pos)
                ;; Scroll the window to show the region without selecting it
                (when-let* ((win (get-buffer-window buf)))
                  (set-window-point win start-pos)
                  (with-selected-window win
                    (recenter)))
                (format "Highlighted %s lines %d-%d"
                        (file-name-nondirectory full-path)
                        start-line end-line)))))))))

(claude-code-ide-make-tool
 :function #'my-claude-pulse-region
 :name "flash_code"
 :description "Open a file and briefly flash/pulse/highlight a region to draw attention to it."
 :args '((:name "filepath"
                :type string
                :description "Path to the file")
         (:name "start_line"
                :type integer
                :description "Starting line number (1-based)")
         (:name "end_line"
                :type integer
                :description "Ending line number (1-based)")))

;;; Org-mode MCP Tools
(defun my-claude-org--call-with-file (filepath fn)
  "Call FN in buffer containing FILEPATH's contents.
Uses existing buffer if file is open, otherwise reads from disk."
  (let* ((full-path (expand-file-name filepath))
         (existing-buf (find-buffer-visiting full-path)))
    (if existing-buf
        (with-current-buffer existing-buf
          (save-excursion
            (funcall fn)))
      (with-temp-buffer
        (insert-file-contents full-path)
        (org-mode)
        (funcall fn)))))

(defun my-claude-org-list-headings (filepath &optional max-depth)
  "List all headings in FILEPATH up to MAX-DEPTH."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file full-path
          (lambda ()
            (let ((headings '())
                  (max-depth (or max-depth 99)))
              (goto-char (point-min))
              (org-map-entries
               (lambda ()
                 (let ((level (org-current-level))
                       (title (org-get-heading t t t t))
                       (line (line-number-at-pos)))
                   (when (<= level max-depth)
                     (push (format "%d:%s%s"
                                   line
                                   (make-string (* 2 (1- level)) ?\s)
                                   title)
                           headings)))))
              (string-join (nreverse headings) "\n"))))))))

(defun my-claude-org-get-heading-content (filepath heading-pattern)
  "Get content under heading matching HEADING-PATTERN in FILEPATH."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file full-path
          (lambda ()
            (goto-char (point-min))
            (let ((found nil)
                  (result nil))
              (org-map-entries
               (lambda ()
                 (when (and (not found)
                            (string-match-p heading-pattern
                                            (org-get-heading t t t t)))
                   (setq found t)
                   (setq result (org-get-entry)))))
              (or result (format "No heading matching '%s' found" heading-pattern)))))))))

(defun my-claude-org-get-subtree (filepath heading-pattern)
  "Get entire subtree under heading matching HEADING-PATTERN."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file full-path
          (lambda ()
            (goto-char (point-min))
            (let ((found nil)
                  (result nil))
              (org-map-entries
               (lambda ()
                 (when (and (not found)
                            (string-match-p heading-pattern
                                            (org-get-heading t t t t)))
                   (setq found t)
                   (setq result
                         (buffer-substring-no-properties
                          (point)
                          (org-end-of-subtree t t))))))
              (or result (format "No heading matching '%s' found" heading-pattern)))))))))

(defun my-claude-org-get-properties (filepath heading-pattern)
  "Get properties of heading matching HEADING-PATTERN."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file full-path
          (lambda ()
            (goto-char (point-min))
            (let ((found nil)
                  (result nil))
              (org-map-entries
               (lambda ()
                 (when (and (not found)
                            (string-match-p heading-pattern
                                            (org-get-heading t t t t)))
                   (setq found t)
                   (setq result (org-entry-properties)))))
              (if result
                  (mapconcat (lambda (p) (format "%s: %s" (car p) (cdr p)))
                             result "\n")
                (format "No heading matching '%s' found" heading-pattern)))))))))

(defun my-claude-org-search-headings (filepath pattern)
  "Search for headings matching PATTERN in FILEPATH."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file full-path
          (lambda ()
            (goto-char (point-min))
            (let ((matches '()))
              (org-map-entries
               (lambda ()
                 (let ((heading (org-get-heading t t t t)))
                   (when (string-match-p pattern heading)
                     (push (format "%d: %s"
                                   (line-number-at-pos)
                                   heading)
                           matches)))))
              (if matches
                  (string-join (nreverse matches) "\n")
                (format "No headings matching '%s'" pattern)))))))))

(defun my-claude-org--call-with-file-for-edit (filepath fn)
  "Call FN in a buffer visiting FILEPATH, saving afterward.
Uses the existing buffer if the file is already open; otherwise
visits the file, runs FN, and kills the buffer afterward.  The buffer is
saved only if FN actually modified it AND it was unmodified beforehand.
If a live buffer already held unsaved edits, FN's edit is applied to the
buffer but nothing is written to disk, so the user's unsaved work is
never silently saved (it stays pending for the user to save)."
  (let* ((full-path (expand-file-name filepath))
         (existing-buf (find-buffer-visiting full-path)))
    (if existing-buf
        (with-current-buffer existing-buf
          (let ((was-modified (buffer-modified-p)))
            (unwind-protect
                (funcall fn)
              (when (and (not was-modified) (buffer-modified-p))
                (save-buffer)))))
      (let ((buf (find-file-noselect full-path)))
        (with-current-buffer buf
          (unwind-protect
              (funcall fn)
            (when (buffer-modified-p) (save-buffer))
            (kill-buffer buf)))))))

(defun my-claude-org--goto-heading (pattern)
  "Move point to the first heading matching PATTERN, or return nil."
  (goto-char (point-min))
  (let (found)
    (org-map-entries
     (lambda ()
       (when (and (not found)
                  (string-match-p pattern (org-get-heading t t t t)))
         (setq found (point)))))
    (when found (goto-char found))
    found))

(defun my-claude-org-insert-heading (filepath title &optional body level parent-pattern)
  "Insert a new heading TITLE (with optional BODY text) into FILEPATH.
LEVEL is the heading depth (1-based, default 1). If PARENT-PATTERN is
given, the new heading is inserted as the last child of the first
heading matching that regex, at LEVEL relative to it (default: one
level deeper than the parent); otherwise it is appended at the end of
the file at LEVEL (default 1)."
  (when (equal body "") (setq body nil))
  (when (equal level "") (setq level nil))
  (when (equal parent-pattern "") (setq parent-pattern nil))
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file-for-edit full-path
          (lambda ()
            (if (and parent-pattern (not (string-empty-p parent-pattern)))
                (if (not (my-claude-org--goto-heading parent-pattern))
                    (format "No heading matching '%s' found" parent-pattern)
                  (let* ((parent-level (org-current-level))
                         (child-level (or level (1+ parent-level))))
                    (org-end-of-subtree t t)
                    (unless (bolp) (insert "\n"))
                    (insert (make-string child-level ?*) " " title "\n")
                    (when (and body (not (string-empty-p body)))
                      (insert body)
                      (unless (string-suffix-p "\n" body) (insert "\n")))
                    (format "Inserted heading %S at level %d under '%s' in %s"
                            title child-level parent-pattern
                            (file-name-nondirectory full-path))))
              (goto-char (point-max))
              (unless (bolp) (insert "\n"))
              (insert (make-string (or level 1) ?*) " " title "\n")
              (when (and body (not (string-empty-p body)))
                (insert body)
                (unless (string-suffix-p "\n" body) (insert "\n")))
              (format "Inserted heading %S at level %d (end of file) in %s"
                      title (or level 1) (file-name-nondirectory full-path)))))))))

(defun my-claude-org-set-property (filepath heading-pattern property value)
  "Set PROPERTY to VALUE in the property drawer of the heading matching
HEADING-PATTERN in FILEPATH. Creates the drawer/property if needed."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file-for-edit full-path
          (lambda ()
            (if (not (my-claude-org--goto-heading heading-pattern))
                (format "No heading matching '%s' found" heading-pattern)
              (org-entry-put (point) property value)
              (format "Set %s=%s on heading matching '%s' in %s"
                      property value heading-pattern
                      (file-name-nondirectory full-path)))))))))

(defun my-claude-org--truthy-p (value)
  "Coerce VALUE (as received from a string-only CLI/MCP bridge) to a boolean.
Nil, the empty string, and \"false\"/\"nil\"/\"no\" (case-insensitively) are
false; anything else — including a real non-nil non-string Lisp value — is
true. This exists because callers like `eclisp' marshal every argument as a
quoted elisp string, so a boolean parameter's \"off\" value often arrives as
the *string* \"false\" rather than as nil, and a bare `(when value ...)'
check would treat that string as truthy."
  (and value
       (not (and (stringp value)
                 (member (downcase value) '("" "false" "nil" "no"))))))

(defun my-claude-org--map-heading-lines (start end fn)
  "Call FN with (POS LEVEL) for each heading line in START..END.
Lines inside #+begin_src/#+begin_example ... #+end_* blocks are skipped.
START must not be inside a block."
  (save-excursion
    (goto-char start)
    (let ((case-fold-search t) blk)
      (while (< (point) end)
        (cond
         (blk (when (looking-at-p blk) (setq blk nil)))
         ((looking-at "[ \t]*#\\+begin_\\(src\\|example\\)\\_>")
          (setq blk (format "[ \t]*#\\+end_%s\\_>" (match-string 1))))
         ((looking-at "\\(\\*+\\)[ \t]")
          (funcall fn (point) (length (match-string 1)))))
        (forward-line 1)))))

(defun my-claude-org--section-end (subtree-p)
  "End of the section of the heading at point, skipping blocks.
With SUBTREE-P, the start of the next heading at the same or a higher
level; otherwise the start of the next heading of any level.  Falls back
to `point-max'."
  (save-excursion
    (org-back-to-heading t)
    (let ((level (and subtree-p (org-current-level))))
      (forward-line 1)
      (catch 'found
        (my-claude-org--map-heading-lines
         (point) (point-max)
         (lambda (pos lvl)
           (when (or (null level) (<= lvl level)) (throw 'found pos))))
        (point-max)))))

(defun my-claude-org--body-region ()
  "Return (START . END) of the body of the heading at point.
START is after the heading line, planning line and property drawer;
END is the start of the next heading of any level (ignoring lines inside
src/example blocks), or end of buffer.
START is clamped to be <= END."
  (save-excursion
    (org-back-to-heading t)
    (let* ((end (my-claude-org--section-end nil))
           (start (progn (forward-line 1)
                         (when (looking-at-p org-planning-line-re)
                           (forward-line 1))
                         (when (looking-at org-property-drawer-re)
                           (goto-char (match-end 0))
                           (forward-line 1))
                         (point))))
      (cons (min (max start (point-min)) end) end))))

(defconst my-claude-org--id-line-re "^[ \t]*:ID:[ \t]+\\(\\S-+\\)"
  "Regexp matching an org `:ID:' property line; group 1 is the id.")

(defun my-claude-org--subtree-region ()
  "Return (START . END) of everything below the heading at point.
START is after the heading line, planning line and property drawer (as in
`my-claude-org--body-region'); END is `org-end-of-subtree' (descendants
included), i.e. the start of the next heading at the same or higher level,
or end of buffer."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (my-claude-org--section-end t))
          (start (car (my-claude-org--body-region))))
      (cons (min start end) end))))

(defun my-claude-org--region-ids (start end &optional no-titles)
  "Return a list of (ID . HEADING-TITLE) for `:ID:' lines in START..END.
Only ids inside a :PROPERTIES: ... :END: drawer count.  With NO-TITLES
(for non-org buffers) the title is nil.  A drawer with no :END: is ignored."
  (let (res (case-fold-search t))
    (save-excursion
      (goto-char start)
      (while (re-search-forward "^[ \t]*:PROPERTIES:[ \t]*$" end t)
        (let ((dstart (point))
              (dend (save-excursion
                      (and (re-search-forward "^[ \t]*:END:[ \t]*$" end t)
                           (match-beginning 0)))))
          (when dend
            (goto-char dstart)
            (while (re-search-forward my-claude-org--id-line-re dend t)
              (let ((id (match-string-no-properties 1)))
                (push (cons id (and (not no-titles)
                                    (save-excursion
                                      (condition-case nil
                                          (progn (org-back-to-heading t)
                                                 (org-get-heading t t t t))
                                        (error "(before first heading)")))))
                      res)))
            (goto-char dend)))))
    (nreverse res)))

(defun my-claude-org--dropped-ids (start end text)
  "Return (ID . TITLE) entries in START..END whose id does not occur in TEXT."
  (let ((kept (with-temp-buffer
                (insert (or text ""))
                (mapcar #'car (my-claude-org--region-ids
                               (point-min) (point-max) t)))))
    (seq-remove (lambda (e) (member (car e) kept))
                (my-claude-org--region-ids start end))))

(defun my-claude-org--format-dropped (dropped)
  "Format DROPPED (list of (ID . TITLE)) for an error message."
  (mapconcat (lambda (e) (format "%s (heading '%s')" (car e) (cdr e)))
             dropped "; "))

(defun my-claude-org--count-headings (start end)
  "Count org headings whose line starts within START..END."
  (let ((n 0))
    (my-claude-org--map-heading-lines start end (lambda (_p _l) (cl-incf n)))
    n))

(defun my-claude-org--text-shallowest-level (text)
  "Return the smallest level of any heading line in TEXT (ignoring lines
inside src/example blocks), or nil."
  (let (lvl)
    (with-temp-buffer
      (insert text)
      (my-claude-org--map-heading-lines
       (point-min) (point-max)
       (lambda (_p l) (setq lvl (min (or lvl 999) l)))))
    lvl))

(defun my-claude-org--replace-subtree (heading-pattern text confirm file-name)
  "Replace everything below the heading at point with TEXT (see
`my-claude-org-append-to-heading', scope \"subtree\").  Returns a message
string; performs no edit when a guard refuses."
  (let* ((level (org-current-level))
         (region (my-claude-org--subtree-region))
         (start (car region))
         (end (cdr region))
         (shallow (my-claude-org--text-shallowest-level text))
         (dropped (my-claude-org--dropped-ids start end text))
         (n-headings (my-claude-org--count-headings start end)))
    (cond
     ((and shallow (<= shallow level))
      (format "Error: refusing to replace subtree of '%s': new text contains a level-%d heading, which is at or above the target's level (%d) and would escape its subtree"
              heading-pattern shallow level))
     ((and dropped (not confirm))
      (format "Error: refusing to replace subtree of '%s': it would discard %d :ID: value(s) not present in the new text, which other documents may link to via id:. Dropped: %s. Keep the :ID: properties in the new text, or pass confirm_drop_ids to proceed."
              heading-pattern (length dropped)
              (my-claude-org--format-dropped dropped)))
     (t
      (delete-region start end)
      (goto-char start)
      (unless (or (bolp) (bobp)) (insert "\n"))
      (insert text)
      (unless (string-suffix-p "\n" text) (insert "\n"))
      (format "Replaced subtree of heading matching '%s' in %s (%d descendant heading(s) replaced%s)"
              heading-pattern file-name n-headings
              (if dropped
                  (format "; discarded %d heading(s) carrying %d :ID: value(s): %s"
                          (length (delete-dups (mapcar #'cdr dropped)))
                          (length dropped)
                          (my-claude-org--format-dropped dropped))
                ""))))))

(defun my-claude-org-append-to-heading (filepath heading-pattern text &optional replace scope confirm-drop-ids)
  "Append TEXT to (or REPLACE) the content of the heading matching
HEADING-PATTERN in FILEPATH.
SCOPE is \"body\" (default; also nil or \"\") or \"subtree\".
\"body\" touches only the heading's own prose (up to the next heading of any
level), leaving subheadings alone.  \"subtree\" operates on everything below
the heading line and its planning/property drawer up to `org-end-of-subtree',
descendants included; append mode then adds TEXT at the end of the subtree.
Subtree replace refuses (with an \"Error: ...\" string and no edit) when TEXT
contains a heading at or above the target's level, or when the discarded
region holds `:ID:' values absent from TEXT unless CONFIRM-DROP-IDS is truthy.
Other values for SCOPE return an error.  Arguments arrive as strings from
`eclisp'."
  (when (equal scope "") (setq scope nil))
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory))
          (replace (my-claude-org--truthy-p replace))
          (confirm (my-claude-org--truthy-p confirm-drop-ids))
          (scope (or scope "body")))
      (cond
       ((not (member scope '("body" "subtree")))
        (format "Error: unknown scope %S (expected \"body\" or \"subtree\")" scope))
       ((not (file-exists-p full-path))
        (format "Error: File not found: %s" full-path))
       ((equal scope "subtree")
        (my-claude-org--call-with-file-for-edit full-path
          (lambda ()
            (cond
             ((not (my-claude-org--goto-heading heading-pattern))
              (format "No heading matching '%s' found" heading-pattern))
             (replace
              (my-claude-org--replace-subtree
               heading-pattern text confirm (file-name-nondirectory full-path)))
             (t
              (goto-char (my-claude-org--section-end t))
              (unless (bolp) (insert "\n"))
              (insert text)
              (unless (string-suffix-p "\n" text) (insert "\n"))
              (format "Appended to subtree of heading matching '%s' in %s"
                      heading-pattern (file-name-nondirectory full-path)))))))
       (t
        (my-claude-org--call-with-file-for-edit full-path
          (lambda ()
            (if (not (my-claude-org--goto-heading heading-pattern))
                (format "No heading matching '%s' found" heading-pattern)
              (let* ((region (my-claude-org--body-region))
                     (body-start (car region))
                     (body-end (cdr region)))
                (if (my-claude-org--text-shallowest-level text)
                    (format "Error: refusing to edit body of '%s': new text contains a heading line, which would silently change the document structure (use scope \"subtree\" or org_insert_heading)"
                            heading-pattern)
                  (when replace
                    (delete-region body-start body-end))
                  (goto-char body-start)
                  (unless replace (goto-char body-end))
                  (unless (or (bolp) (bobp)) (insert "\n"))
                  (insert text)
                  (unless (string-suffix-p "\n" text) (insert "\n"))
                  (format "%s body of heading matching '%s' in %s"
                          (if replace "Replaced" "Appended to")
                          heading-pattern (file-name-nondirectory full-path))))))))))))

(defun my-claude-org-delete-heading (filepath heading-pattern &optional confirm-drop-ids)
  "Delete the heading matching HEADING-PATTERN in FILEPATH and its whole subtree.
Refuses (no edit) when the subtree, including the heading's own property
drawer, contains `:ID:' values, listing them, unless CONFIRM-DROP-IDS is
truthy: other documents may link to them via id:."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory))
          (confirm (my-claude-org--truthy-p confirm-drop-ids)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file-for-edit full-path
          (lambda ()
            (if (not (my-claude-org--goto-heading heading-pattern))
                (format "No heading matching '%s' found" heading-pattern)
              (let* ((beg (line-beginning-position))
                     (end (my-claude-org--section-end t))
                     (ids (my-claude-org--region-ids beg end))
                     (n (my-claude-org--count-headings beg end)))
                (if (and ids (not confirm))
                    (format "Error: refusing to delete '%s': subtree holds %d :ID: value(s) that other documents may link to via id:. Would drop: %s. Pass confirm_drop_ids to proceed."
                            heading-pattern (length ids)
                            (my-claude-org--format-dropped ids))
                  (delete-region beg end)
                  (format "Deleted heading matching '%s' in %s (%d heading(s)%s)"
                          heading-pattern (file-name-nondirectory full-path) n
                          (if ids
                              (format ", %d :ID: value(s) discarded: %s" (length ids)
                                      (my-claude-org--format-dropped ids))
                            "")))))))))))

(defun my-claude-org-set-todo-state (filepath heading-pattern state)
  "Set the TODO/state keyword of the heading matching HEADING-PATTERN in
FILEPATH to STATE (e.g. \"TODO\", \"DONE\", \"CANCELLED\", or \"\" to clear)."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file-for-edit full-path
          (lambda ()
            (if (not (my-claude-org--goto-heading heading-pattern))
                (format "No heading matching '%s' found" heading-pattern)
              (org-todo (if (string-empty-p state) 'none state))
              (format "Set state to %s on heading matching '%s' in %s"
                      (if (string-empty-p state) "(none)" state)
                      heading-pattern (file-name-nondirectory full-path)))))))))

(defun my-claude-org-get-heading-at-line (filepath line-number)
  "Get the subtree at LINE-NUMBER in FILEPATH."
  (claude-code-ide-mcp-server-with-session-context nil
    (let ((full-path (expand-file-name filepath default-directory)))
      (if (not (file-exists-p full-path))
          (format "Error: File not found: %s" full-path)
        (my-claude-org--call-with-file full-path
          (lambda ()
            (goto-char (point-min))
            (forward-line (1- line-number))
            (if (org-at-heading-p)
                (buffer-substring-no-properties
                 (point)
                 (org-end-of-subtree t t))
              (format "No heading at line %d" line-number))))))))

;;;; Register the tools

(claude-code-ide-make-tool
 :function #'my-claude-org-list-headings
 :name "org_list_headings"
 :description "List all headings in an org file with line numbers. Returns indented outline showing document structure. Use this first to understand the structure of an org file."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "max_depth"
          :type integer
          :description "Maximum heading depth to include (optional)"
          :optional t)))

(claude-code-ide-make-tool
 :function #'my-claude-org-get-heading-content
 :name "org_get_heading_content"
 :description "Get the content (body text) under a specific heading, not including subheadings. Use when you need just the text of one section."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")))

(claude-code-ide-make-tool
 :function #'my-claude-org-get-subtree
 :name "org_get_subtree"
 :description "Get an entire subtree (heading + all content + all subheadings) under a matching heading. Use when you need a section and all its children."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")))

(claude-code-ide-make-tool
 :function #'my-claude-org-get-properties
 :name "org_get_properties"
 :description "Get all properties of a heading (from its property drawer)."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")))

(claude-code-ide-make-tool
 :function #'my-claude-org-search-headings
 :name "org_search_headings"
 :description "Search for headings matching a pattern. Returns matching headings with line numbers."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "pattern"
          :type string
          :description "Regex pattern to search for in heading titles")))

(claude-code-ide-make-tool
 :function #'my-claude-org-get-heading-at-line
 :name "org_get_heading_at_line"
 :description "Get the subtree starting at a specific line number. Use after org_list_headings to fetch a section by its line number."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "line_number"
          :type integer
          :description "Line number where the heading starts")))

(claude-code-ide-make-tool
 :function #'my-claude-org-insert-heading
 :name "org_insert_heading"
 :description "Insert a new heading (with optional body text) into an org file. Without parent_pattern, appends at the end of the file. With parent_pattern, inserts as the last child of the first matching heading."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "title"
          :type string
          :description "Title text of the new heading (without leading asterisks)")
         (:name "body"
          :type string
          :description "Optional body text to insert under the new heading"
          :optional t)
         (:name "level"
          :type integer
          :description "Heading depth, 1-based. Defaults to 1 at top level, or one deeper than the parent when parent_pattern is given."
          :optional t)
         (:name "parent_pattern"
          :type string
          :description "Regex matching a heading to insert this one under, as its last child (optional)"
          :optional t)))

(claude-code-ide-make-tool
 :function #'my-claude-org-set-property
 :name "org_set_property"
 :description "Set a property (in the property drawer) of a heading matching a pattern. Creates the drawer or property if it doesn't already exist."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")
         (:name "property"
          :type string
          :description "Property name, e.g. STATUS or DEADLINE")
         (:name "value"
          :type string
          :description "Value to set the property to")))

(claude-code-ide-make-tool
 :function #'my-claude-org-append-to-heading
 :name "org_append_to_heading"
 :description "Append text to (or replace) the body of a heading matching a pattern. Default scope \"body\" leaves subheadings untouched. Scope \"subtree\" operates on everything below the heading (descendants included): replace rewrites the children too (refuses if the text has a heading at/above the target's level, or if it would drop :ID: values unless confirm_drop_ids is true); append adds at the end of the subtree."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")
         (:name "text"
          :type string
          :description "Text to append to (or replace) the heading's body")
         (:name "replace"
          :type boolean
          :description "If true, replace the existing body instead of appending. Pass \"\" or \"false\" (or omit) for the default append behavior."
          :optional t)
         (:name "scope"
          :type string
          :description "\"body\" (default) or \"subtree\" (include descendant headings)."
          :optional t)
         (:name "confirm_drop_ids"
          :type boolean
          :description "Subtree replace only: allow discarding :ID: values not present in the new text."
          :optional t)))

(claude-code-ide-make-tool
 :function #'my-claude-org-delete-heading
 :name "org_delete_heading"
 :description "Delete a heading matching a pattern together with its whole subtree. Refuses and lists the :ID: values that would be lost (other documents may link via id:) unless confirm_drop_ids is true."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")
         (:name "confirm_drop_ids"
          :type boolean
          :description "If true, delete even though the subtree contains :ID: values."
          :optional t)))

(claude-code-ide-make-tool
 :function #'my-claude-org-set-todo-state
 :name "org_set_todo_state"
 :description "Set the TODO/state keyword (e.g. TODO, DONE, CANCELLED) of a heading matching a pattern. Pass an empty string to clear the state."
 :args '((:name "filepath"
          :type string
          :description "Path to the org file")
         (:name "heading_pattern"
          :type string
          :description "Regex pattern to match the heading title")
         (:name "state"
          :type string
          :description "New TODO state keyword, or empty string to clear")))

(defun my-claude-get-cursor-position ()
  "Return the current cursor position in the active Emacs buffer.
Includes file path, line number, and org heading if applicable.
Skips the *claude-code* buffer to find the user's actual editing buffer."
  (claude-code-ide-mcp-server-with-session-context nil
    (let* ((buf (or (cl-find-if
                     (lambda (w)
                       (not (string-prefix-p "*claude-code"
                                             (buffer-name (window-buffer w)))))
                     (window-list nil 'no-minibuf))
                    (selected-window)))
           (buf (if (windowp buf) (window-buffer buf) buf))
           (file (buffer-file-name buf))
           (line (with-current-buffer buf (line-number-at-pos))))
      (with-current-buffer buf
        (let ((org-heading
               (when (derived-mode-p 'org-mode)
                 (save-excursion
                   (org-back-to-heading-or-point-min t)
                   (when (org-at-heading-p)
                     (org-get-heading t t t t))))))
          (if org-heading
              (format "file: %s\nline: %d\norg-heading: %s"
                      (or file (buffer-name)) line org-heading)
            (format "file: %s\nline: %d"
                    (or file (buffer-name)) line)))))))

(claude-code-ide-make-tool
 :function #'my-claude-get-cursor-position
 :name "get_cursor_position"
 :description "Get the current cursor position in the active Emacs buffer: file path, line number, and (if in an org file) the heading the cursor is under."
 :args '())

(provide 'claude-mcp-tools)
;;; claude-mcp-tools.el ends here
