% Spectra is a layout-only spanner, not a Voice or a MIDI performer. Command
% column bounds let LilyPond break it with the staff, including across pages.
#(define (carmen-spectra direction height draw)
   (lambda (context)
     (let ((span #f))
       (make-engraver
        ((process-music engraver)
         (unless span
           (set! span (ly:engraver-make-grob engraver 'TextSpanner '()))
           (ly:spanner-set-bound! span LEFT (ly:context-property context 'currentCommandColumn))
           (ly:grob-set-property! span 'outside-staff-priority 2000)
           (ly:grob-set-property! span 'outside-staff-padding 1.2)
           ;; The line breaker needs a height before horizontal positions exist.
           (ly:grob-set-property! span 'Y-extent
             (if (ly:version? >= '(2 25 0))
                 (grob::unpure-Y-extent-from-stencil (lambda (g start end) (cons 0 height)))
                 ly:grob::stencil-height))
           (ly:grob-set-property! span 'direction direction)
           (ly:grob-set-property! span 'layer 2)
           (ly:grob-set-property! span 'font-shape 'upright)
           (ly:grob-set-property! span 'stencil draw)))
        ((finalize engraver)
         (when span
           (ly:spanner-set-bound! span RIGHT (ly:context-property context 'currentCommandColumn))))))))

#(define (carmen-at t points)
   (let loop ((p points))
     (cond ((or (null? (cdr p)) (<= t (caar p))) (cadar p))
           ((>= t (caadr p)) (loop (cdr p)))
           (else (+ (cadar p) (* (- (cadadr p) (cadar p))
                                (/ (- t (caar p)) (- (caadr p) (caar p)))))))))

#(define (carmen-width stencil)
   (interval-length (ly:stencil-extent stencil X)))

#(define (carmen-span grob)
   (let ((sys (ly:grob-system grob)))
     (- (ly:grob-relative-coordinate (ly:spanner-bound grob RIGHT) sys X)
        (ly:grob-relative-coordinate grob sys X))))

#(define (carmen-center grob)
   (/ (- (carmen-span grob) (ly:grob-relative-coordinate grob (ly:grob-system grob) X)) 2))

% Keep captions inside the line even at the release, or on narrow paper.
#(define (carmen-label grob markup x y left right)
   (let* ((text (grob-interpret-markup grob markup))
          (scale (min 1 (/ (max 0.01 (- right left)) (max 1 (carmen-width text)))))
          (half (* 0.5 scale (carmen-width text)))
          (center (max (+ left half) (min x (- right half)))))
     (ly:stencil-translate
      (ly:stencil-aligned-to (ly:stencil-aligned-to (ly:stencil-scale text scale scale) X CENTER) Y DOWN)
      (cons center y))))

% Fit real ink in two tiers, reserving space for endpoints before interior bends.
#(define (carmen-captions grob texts left right baseline)
   (let ((ink empty-stencil) (boxes '()))
     (define (place text x tier scale)
       (let* ((half (* 0.5 scale (carmen-width text)))
              (center (max (+ left half) (min x (- right half))))
              (lo (- center half)) (hi (+ center half)))
         (and (<= hi right)
              (not (any (lambda (box)
                          (and (= tier (car box)) (< lo (+ (caddr box) 0.55))
                               (> hi (- (cadr box) 0.55)))) boxes))
              (begin
                (set! boxes (cons (list tier lo hi) boxes))
                (set! ink (ly:stencil-add ink
                           (ly:stencil-translate
                            (ly:stencil-aligned-to
                             (ly:stencil-aligned-to (ly:stencil-scale text scale scale) X CENTER) Y DOWN)
                            (cons center (+ baseline (* tier 2.45))))))
                #t))))
     (for-each
      (lambda (pt)
        (let ((text (grob-interpret-markup grob (cadr pt))) (x (car pt)))
          (or (place text x 0 1) (place text x 1 1)
              (place text x 0 0.88) (place text x 1 0.88))))
      (stable-sort texts (lambda (u v) (> (caddr u) (caddr v)))))
     ink))

#(define (carmen-key entries)
   (carmen-spectra DOWN (* 2.5 (length entries))
   (lambda (grob)
     (let* ((width (carmen-span grob))
            (columns (ly:grob-array->list (ly:grob-object (ly:grob-system grob) 'columns)))
            (time (lambda (col) (ly:moment-main (ly:grob-property col 'when))))
            (visible (filter (lambda (item) (and (<= (time (car columns)) (caddr item))
                                                 (< (caddr item) (time (last columns))))) entries))
            (items (map (lambda (item)
                          (make-line-markup
                           (list (make-bold-markup (make-italic-markup (car item)))
                                 (make-fontsize-markup -1 (cadr item))))) visible))
            (line (make-fontsize-markup -1 (make-line-markup (list-join items (make-hspace-markup 2)))))
            (key (if (> (carmen-width (grob-interpret-markup grob line)) width)
                     (make-fontsize-markup -1 (make-center-column-markup items)) line)))
       (if (null? items) empty-stencil
           (carmen-label grob key (carmen-center grob) 0 0 width))))))

#(define* (carmen-contours technical registration bars cues rows #:optional (marker #f))
   (carmen-spectra UP (+ 5 (* 9.5 (length rows)))
   (lambda (grob)
     (define system (ly:grob-system grob))
     (define columns (ly:grob-array->list (ly:grob-object system 'columns)))
     (define (time col) (ly:moment-main (ly:grob-property col 'when)))
     (define start (time (car columns)))
     (define end (time (last columns)))
     (define width (carmen-span grob))
     (define origin (ly:grob-relative-coordinate grob system X))
     ;; Prefer the attack over the preceding barline/accidentals. Interpolate
     ;; inside held notes using exact written moments, never playback seconds.
     (define (anchor col)
       (and (not (ly:grob-property col 'non-musical #f))
            (zero? (ly:moment-grace (ly:grob-property col 'when)))
            (< (time col) end)
            (let* ((elements (ly:grob-object col 'elements))
                   (heads (if (ly:grob-array? elements) (ly:grob-array->list elements) '()))
                   (head (find (lambda (g) (or (grob::has-interface g 'note-head-interface)
                                               (grob::has-interface g 'rest-interface))) heads))
                   (center (if head (interval-center (ly:grob-extent head col X)) 0)))
              (list (time col) (+ (- (ly:grob-relative-coordinate col system X) origin) center)))))
     (define attacks (append (filter-map anchor columns) (list (list end width))))
     (define anchors (if (> (caar attacks) start)
                         (cons (list start (min 7 (/ (cadar attacks) 2))) attacks) attacks))
     (define (x t) (carmen-at t anchors))
     (define (on-line? t) (and (<= start t) (< t end)))
     (define ticks
       (append-map
        (lambda (bar)
          (let ((a (car bar)) (b (cadr bar)) (d (caddr bar)))
            (cond ((or (>= a end) (<= b start)) '())
                  ((or (zero? d) (> (* d (- b a)) 32)) (list a))
                  (else (iota (ceiling (* d (- b a))) a (/ 1 d)))))) bars))
     (define diamond (make-path-stencil '(moveto 0 0.27 lineto 0.32 0 lineto 0 -0.27
                                           lineto -0.32 0 closepath) 0 1 1 #t))
     (define (caption text)
       (if technical
           (make-fontsize-markup -2 (make-bold-markup (make-sans-markup text)))
           (make-fontsize-markup -1 (make-italic-markup text))))
     (define (clip points)
       (let ((lo (max start (caar points))) (hi (min end (car (last points)))))
         (and (< lo hi)
              (let* ((p (filter (lambda (pt) (and (<= lo (car pt)) (< (car pt) hi))) points))
                     (a (if (and (pair? p) (= (caar p) lo)) p
                            (cons (list lo (carmen-at lo points) #f) p)))
                     (b (if (= hi (car (last points))) (last points) (list hi (carmen-at hi points) #f))))
                (append a (list b))))))
     (define (title lane first)
       (let* ((name (make-fontsize-markup -1 (make-bold-markup (make-italic-markup (car lane)))))
              (role (make-fontsize-markup -4 (make-bold-markup (make-sans-markup (cadr lane)))))
              (left 0.85) (right (min 10 (- first 0.85))) (center (/ (+ left right) 2))
              (needed (max (carmen-width (grob-interpret-markup grob name))
                           (carmen-width (grob-interpret-markup grob role)))))
         (if (>= (- right left) (* 0.85 needed))
             (ly:stencil-add (carmen-label grob name center 2.35 left right)
                             (carmen-label grob role center 0.55 left right))
             (carmen-label grob (make-line-markup (list name role)) left -3.25 left width))))
     (define (row lane)
       (let ((segments (filter-map clip (cddr lane))) (ink empty-stencil))
         (define (add stencil) (set! ink (ly:stencil-add ink stencil)))
         (define (draw p)
           (let* ((lo (caar p)) (hi (car (last p)))
                  (path (map (lambda (pt) (list (x (car pt)) (* 4.68 (cadr pt)) (caddr pt))) p)))
             (for-each (lambda (u v) (add (make-line-stencil 0.087 (car u) (cadr u) (car v) (cadr v))))
                       (drop-right path 1) (cdr path))
             (for-each
              (lambda (t)
                (when (and (> t lo) (< t hi) (not (caddr (or (assoc t p) '(0 0 #f)))))
                  (let* ((xx (x t)) (yy (carmen-at xx path)) (size (if (assoc t bars) 1.0 0.38)))
                    (add (make-line-stencil 0.065 xx yy xx (- yy size)))))) ticks)
             (for-each (lambda (pt source)
                         (when (caddr pt)
                           (add (ly:stencil-translate (if marker (marker diamond source) diamond)
                                                     (cons (car pt) (cadr pt))))))
                       path p)
             (let* ((marks (filter (lambda (pt) (and (caddr pt) (not (string-null? (caddr pt))))) path))
                    (edges (and (pair? marks) (list (car marks) (last marks)))))
               (map (lambda (pt)
                      (list (car pt) (caption (caddr pt))
                            (if (memq pt edges) 5 (abs (- (cadr pt) (carmen-at (car pt) edges))))))
                    marks))))
         (and (pair? segments)
              (let* ((texts (append-map draw segments))
                     (name (title lane (x (caaar segments))))
                     (baseline (+ 0.6 (max 4.3 (cdr (ly:stencil-extent ink Y))))))
                (ly:stencil-add ink name (carmen-captions grob texts 0.85 (- width 0.45) baseline))))))
     (define labels
       (filter-map
        (lambda (cue)
          (and (on-line? (car cue)) (or (cadr cue) (= (car cue) start))
               (list (x (car cue)) (make-fontsize-markup -2 (make-italic-markup (caddr cue))) 0))) cues))
     (define heading
       (if (or (null? registration) (not (zero? start))) empty-stencil
           (carmen-label
            grob (make-line-markup
                  (list (make-box-markup (make-fontsize-markup -2 (make-bold-markup (car registration))))
                        (make-bold-markup (make-italic-markup (cadr registration)))
                        (make-fontsize-markup -1 (string-append "  —  " (caddr registration)))))
            (carmen-center grob) 0 0 width)))
     (let ((visible (filter-map row rows)))
       (if (and (null? visible) (null? labels) (or (null? registration) (not (zero? start))))
           empty-stencil
           (let* ((ink (stack-stencils Y DOWN 1.35
                         (append (list heading) visible
                                 (if (null? labels) '() (list (carmen-captions grob labels 0.85 width 0))))))
                  (extent (ly:stencil-extent ink Y)))
             (ly:make-stencil (ly:stencil-expr ink) (ly:stencil-extent ink X)
                              (cons (car extent) (+ (cdr extent) 1.8)))))))))
