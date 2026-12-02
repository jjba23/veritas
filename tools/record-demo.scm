;; veritas
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Record assets/veritas-demo.gif: run veritas for real, draw what it printed
;; into terminal frames, and join the frames into the GIF the README shows.
;;
;; Nothing here is a typed-in transcript.  A scene names the line the prompt
;; shows, the argv to run and where the recording stops reading it; the
;; recorder keeps the output with its escapes, and the frames reveal it a line
;; at a time -- so the image goes stale exactly when a real run's output does.
;;
;; Two programs draw it: a headless Chrome turns one frame of HTML into one PNG,
;; and ImageMagick joins the PNGs, delays and all, into the GIF.  Veritas itself
;; has to be runnable, so the whole thing goes through the project's
;; environment:
;;
;;   guix shell -m manifest.scm -- maak demo
;;
;; or, with the dependencies already on the load path:
;;
;;   guile tools/record-demo.scm
;;
;;; Code:

(use-modules (ice-9 format)
             (ice-9 popen)
             (ice-9 rdelim)
             (ice-9 regex)
             (srfi srfi-1))

;; ====== What is recorded ======

;; The line the prompt shows, the argv it stands for, and the marker the
;; recording stops at -- #f to keep everything the command printed.  The demo
;; is the file the README points at, and it fails one assertion on purpose: a
;; report is only trustworthy if a failure reads clearly.  Its run carries on
;; past the summary to say the process exits non-zero, which is what a failing
;; run is worth in a pipeline; the GIF stops at the summary, because it shows
;; the shape of a run and not the story of one.
(define scenes
  (list (list "veritas --version"
              '("./bin/veritas" "--version")
              #f)
        (list "guile -L ./src examples/demo.scm"
              '("guile" "-L" "./src" "examples/demo.scm")
              "counted ")))

(define gif-path "assets/veritas-demo.gif")

(define frames-dir "reports/demo-frames")

;; Geometry, in CSS pixels.  Every frame is the size of the tallest one, so the
;; window does not jump while the run goes on.
(define card-width 700)
(define line-height 24)
(define body-padding 28)
(define title-bar-height 44)

;; Columns the card holds before a line would print past its edge.
(define card-columns 72)

;; ====== Running the scenes ======

(define (capture argv)
  "Return what ARGV printed on stdout, as a list of lines with escapes."
  (let* ((port (apply open-pipe* OPEN_READ argv))
         (lines (let loop ((lines '()))
                  (let ((line (read-line port)))
                    (if (eof-object? line)
                        (reverse lines)
                        (loop (cons line lines)))))))
    ;; A scene is allowed to exit non-zero: the demo fails on purpose.
    (close-pipe port)
    lines))

(define (up-to lines marker)
  "Return LINES through the one carrying MARKER, and stop there.

When no line carries it, LINES comes back whole."
  (let loop ((lines lines) (kept '()))
    (cond ((null? lines) (reverse kept))
          (else (let ((kept (cons (car lines) kept)))
                  (if (string-contains (car lines) marker)
                      (reverse kept)
                      (loop (cdr lines) kept)))))))

(define (trim-blanks lines)
  (reverse (drop-while string-null? (reverse (drop-while string-null? lines)))))

;; ====== Escapes and colours ======

;; An SGR sequence: ESC [ parameters m.
(define sgr (make-regexp "\x1b\\[([0-9;]*)m"))

;; The sixteen colours a terminal names, in the inks this card is drawn with.
(define palette
  '((30 . "#6e7681")
    (31 . "#ff7b72")
    (32 . "#3fb950")
    (33 . "#d29922")
    (34 . "#58a6ff")
    (35 . "#bc8cff")
    (36 . "#39c5cf")
    (37 . "#b1bac4")
    (90 . "#6e7681")
    (91 . "#ffa198")
    (92 . "#56d364")
    (93 . "#e3b341")
    (94 . "#79c0ff")
    (95 . "#d2a8ff")
    (96 . "#56d4dd")
    (97 . "#f0f6fc")))

;; A style is (bold? dim? colour), the colour being a CSS ink or #f.
(define plain-style (list #f #f #f))

(define (sgr-step style codes)
  "Return STYLE after the SGR CODES."
  (fold (lambda (code style)
          (let ((bold (first style))
                (dim (second style))
                (colour (third style)))
            (cond ((= code 0) plain-style)
                  ((= code 1) (list #t dim colour))
                  ((= code 2) (list bold #t colour))
                  ((= code 22) (list #f #f colour))
                  ((= code 39) (list bold dim #f))
                  ((assv code palette) (list bold dim (cdr (assv code palette))))
                  (else style))))
        style
        codes))

(define (html-escape text)
  (with-output-to-string
    (lambda ()
      (string-for-each (lambda (character)
                         (display (case character
                                    ((#\&) "&amp;")
                                    ((#\<) "&lt;")
                                    ((#\>) "&gt;")
                                    ((#\") "&quot;")
                                    (else (string character)))))
                       text))))

(define (style-attribute style)
  (let ((bold (first style))
        (dim (second style))
        (colour (third style)))
    (string-append (if bold "font-weight:700;" "")
                   (if dim "opacity:.72;" "")
                   (if colour (format #f "color:~a;" colour) ""))))

(define (span style text)
  "Return TEXT as HTML, painted with STYLE."
  (if (string=? text "")
      ""
      (let ((attribute (style-attribute style)))
        (if (string=? attribute "")
            (html-escape text)
            (format #f "<span style=\"~a\">~a</span>"
                    attribute
                    (html-escape text))))))

(define (ansi-line line)
  "Return LINE with its escapes turned into spans."
  (let loop ((offset 0) (style plain-style) (pieces '()))
    (let ((found (regexp-exec sgr line offset)))
      (if (not found)
          (string-concatenate-reverse
           (cons (span style (substring line offset)) pieces))
          (loop (match:end found)
                (sgr-step style
                          (filter-map (lambda (piece)
                                        (and (not (string=? piece ""))
                                             (string->number piece)))
                                      (string-split (match:substring found 1)
                                                    #\;)))
                (cons (span style (substring line offset (match:start found)))
                      pieces))))))

;; ====== The frames ======

(define (prompt-line command)
  (format #f "<span class=\"prompt\">❯</span> <span class=\"cmd\">~a</span>"
          (html-escape command)))

(define (reveal history prompt steps)
  "Return the frames that show HISTORY, PROMPT and STEPS one line at a time."
  (let loop ((shown (append history (list prompt)))
             (rest steps)
             (frames '()))
    (if (null? rest)
        (reverse (cons shown frames))
        (loop (append shown (list (car rest)))
              (cdr rest)
              (cons shown frames)))))

(define (frames-of scenes)
  "Return every frame of the recording, each a list of HTML lines."
  (let loop ((rest scenes) (history '()) (frames '()))
    (if (null? rest)
        (reverse frames)
        (let* ((command (first (first rest)))
               (steps (cdr (first rest)))
               (prompt (prompt-line command)))
          (loop (cdr rest)
                (append history (list prompt) steps (list ""))
                (append (reverse (reveal history prompt steps)) frames))))))

(define (columns line)
  "Return the columns LINE prints in, counting a wide character as two."
  (string-fold (lambda (character columns)
                 (+ columns (if (char>? character #\x2500) 2 1)))
               0
               line))

(define (scene-output command argv stop)
  "Return the HTML lines COMMAND printed, stopping at STOP."
  (let* ((lines (capture argv))
         (kept (trim-blanks (if stop (up-to lines stop) lines))))
    ;; A scene that printed nothing is a scene that did not run, and a GIF of a
    ;; broken environment is worse than no GIF.
    (when (null? kept)
      (error "record-demo: the scene printed nothing" command))
    (for-each (lambda (line)
                (when (> (columns line) card-columns)
                  (error "record-demo: a line prints past the card" line)))
              kept)
    (map ansi-line kept)))

(define (recorded-scenes)
  (map (lambda (scene)
         (cons (first scene)
               (scene-output (first scene) (second scene) (third scene))))
       scenes))

;; ====== One frame, drawn ======

(define page-style
  (format #f "
    html, body { margin: 0; padding: 0; }
    body {
      padding: ~apx;
      background: #0a0d14;
      font-family: ui-sans-serif, -apple-system, \"Segoe UI\", Roboto, Arial, sans-serif;
    }
    .card {
      width: ~apx;
      border: 1px solid #232a35;
      border-radius: 12px;
      overflow: hidden;
      background: #0d1117;
    }
    .bar {
      height: ~apx;
      display: flex;
      align-items: center;
      gap: 8px;
      padding: 0 16px;
      background: #161b22;
      border-bottom: 1px solid #232a35;
    }
    .dot { width: 12px; height: 12px; border-radius: 50%; }
    .title { margin-left: 10px; color: #8b949e; font-size: 13px; }
    .term {
      padding: 18px 22px 22px;
      color: #c9d1d9;
      font-family: \"DejaVu Sans Mono\", \"Liberation Mono\", ui-monospace, monospace;
      font-size: 15px;
      line-height: ~apx;
    }
    .line { min-height: ~apx; white-space: pre; }
    .prompt { color: #3fb950; font-weight: 700; }
    .cmd { color: #e6edf3; }"
          body-padding card-width title-bar-height line-height line-height))

(define (page lines card-min-height)
  "Return one frame of HTML: LINES inside a card at least CARD-MIN-HEIGHT tall.

Every frame draws the same card, taller than the run needs from the first
frame, so what changes from one frame to the next is a line of text appearing
and nothing else -- which is what lets the GIF keep only those pixels."
  (format #f "<!doctype html>
<html><head><meta charset=\"utf-8\"><style>~a</style></head>
<body><div class=\"card\" style=\"min-height:~apx\">
<div class=\"bar\"><span class=\"dot\" style=\"background:#ff5f57\"></span><span class=\"dot\" style=\"background:#febc2e\"></span><span class=\"dot\" style=\"background:#28c840\"></span><span class=\"title\">veritas — examples/demo.scm</span></div>
<div class=\"term\">~a</div>
</div></body></html>"
          page-style
          card-min-height
          (string-join (map (lambda (line)
                              (format #f "<div class=\"line\">~a</div>" line))
                            lines)
                       "\n")))

(define (frame-height line-count)
  "Return the height a frame of LINE-COUNT lines needs, in CSS pixels."
  (+ (* 2 body-padding)
     title-bar-height
     1                             ; the bar's border
     18 22                         ; the terminal's own padding
     2                             ; the card's border
     (* line-height (max 1 line-count))))

(define (card-height line-count)
  "Return the height of the card itself, in CSS pixels."
  (- (frame-height line-count) (* 2 body-padding)))

(define (chrome)
  "Return the path of a Chrome on PATH, or fail saying there is none."
  (let ((names '("google-chrome" "google-chrome-stable" "chromium"
                 "chromium-browser")))
    (let loop ((dirs (string-split (or (getenv "PATH") "") #\:)))
      (if (null? dirs)
          (error "record-demo: no Chrome on PATH to draw a frame with")
          (let ((found (find (lambda (name)
                               (let ((path (string-append (first dirs) "/" name)))
                                 (and (file-exists? path)
                                      (access? path X_OK))))
                             names)))
            (if found
                (string-append (first dirs) "/" found)
                (loop (cdr dirs))))))))

(define (draw! html height index)
  "Draw one frame of HTML, and return the PNG it became."
  (let* ((stem (format #f "~a/frame-~3,'0d" frames-dir index))
         (page-path (string-append stem ".html"))
         (png (string-append stem ".png")))
    (call-with-output-file page-path
      (lambda (port) (display html port)))
    (system* (chrome) "--headless" "--disable-gpu" "--no-sandbox"
             "--hide-scrollbars" "--force-device-scale-factor=2"
             (format #f "--window-size=~a,~a"
                     (+ card-width (* 2 body-padding) 2)
                     height)
             (format #f "--screenshot=~a" png)
             (format #f "file://~a/~a" (getcwd) page-path))
    (unless (file-exists? png)
      (error "record-demo: Chrome drew no frame" page-path))
    png))

(define (tallest frames)
  (apply max (map length frames)))

;; ====== The GIF ======

(define (assemble! frames delays)
  "Join FRAMES, each with its DELAY in hundredths of a second, into the GIF.

A frame is drawn at twice its size and halved here, which is what makes the
text of a small card read cleanly.  ImageMagick writes the frames in the few
inks a terminal has, and `gifsicle' drops the pixels that did not change from
one frame to the next: a GIF of every pixel of every frame is several
megabytes."
  (when (file-exists? gif-path)
    (delete-file gif-path))
  (let ((raw (string-append frames-dir "/demo.gif")))
    (apply system*
           "magick"
           (append (append-map (lambda (png delay)
                                 (list "-delay" (number->string delay) png))
                               frames delays)
                   (list "-filter" "Lanczos" "-resize" "50%"
                         "-dither" "None"
                         "-colors" "128"
                         "-loop" "0" raw)))
    (system* "gifsicle" "-O3" "--lossy=60" "-o" gif-path raw)
    (delete-file raw))
  (unless (file-exists? gif-path)
    (error "record-demo: the frames were not joined into a GIF")))

;; ====== The recording ======

(define (record!)
  (system* "mkdir" "-p" frames-dir)
  (let* ((frames (frames-of (recorded-scenes)))
         (lines (tallest frames))
         (height (frame-height lines))
         (pngs (map (lambda (frame index)
                      (draw! (page frame (card-height lines)) height index))
                    frames
                    (iota (length frames)))))
    ;; A line every 120ms reads at a glance, and the finished run holds long
    ;; enough to be read twice.
    (assemble! pngs
               (append (make-list (1- (length pngs)) 12)
                       (list 420)))
    (format (current-output-port)
            "Recorded ~a: ~a frames, ~a x ~a.\n"
            gif-path
            (length frames)
            (+ card-width (* 2 body-padding) 2)
            height)))

(record!)
