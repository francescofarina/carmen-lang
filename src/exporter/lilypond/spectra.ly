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

% Share the space between neighbouring captions without shifting the points.
#(define (carmen-captions grob texts left right)
   (let loop ((remaining texts) (lo left) (ink empty-stencil))
     (if (null? remaining) ink
         (let* ((pt (car remaining)) (xx (car pt)) (next (cdr remaining))
                (hi (if (null? next) right (/ (+ xx (caar next)) 2)))
                (label (carmen-label grob (caddr pt) xx (cadr pt) (+ lo 0.18) (- hi 0.18))))
           (loop next hi (ly:stencil-add ink label))))))

#(define (carmen-key entries)
   (carmen-spectra DOWN (* 2.5 (length entries))
   (lambda (grob)
     (let* ((width (carmen-span grob))
            (items (map (lambda (item)
                          (make-line-markup
                           (list (make-bold-markup (make-italic-markup (car item)))
                                 (make-fontsize-markup -1 (cadr item))))) entries))
            (line (make-fontsize-markup -1 (make-line-markup (list-join items (make-hspace-markup 2)))))
            (key (if (> (carmen-width (grob-interpret-markup grob line)) width)
                     (make-fontsize-markup -1 (make-center-column-markup items)) line)))
       (carmen-label grob key (carmen-center grob) 0 0 width)))))

#(define (carmen-contours technical registration bars cues rows)
   (carmen-spectra UP (+ 5 (* 7.5 (length rows)))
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
            (let* ((heads (ly:grob-array->list (ly:grob-object col 'elements)))
                   (head (find (lambda (g) (or (grob::has-interface g 'note-head-interface)
                                               (grob::has-interface g 'rest-interface))) heads))
                   (center (if head (interval-center (ly:grob-extent head col X)) 0)))
              (list (time col) (+ (- (ly:grob-relative-coordinate col system X) origin) center)))))
     (define attacks (append (filter-map anchor columns) (list (list end width))))
     (define anchors (if (> (caar attacks) start)
                         (cons (list start (min 7 (/ (cadar attacks) 2))) attacks) attacks))
     (define (x t) (carmen-at t anchors))
     (define first (x start))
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
     (define (row lane)
       (let* ((points (cddr lane))
              (p (filter (lambda (pt) (on-line? (car pt))) points))
              (a (if (and (pair? p) (= (caar p) start)) p
                     (cons (list start (carmen-at start points) #f) p)))
              (b (if (= end (car (last points))) (last points) (list end (carmen-at end points) #f)))
              (path (map (lambda (pt) (list (x (car pt)) (* 4.68 (cadr pt)) (caddr pt)))
                         (append a (list b))))
              (center (min 2 (- first 7.8)))
              (ink (stencil-whiteout-box (ly:stencil-add
                    (carmen-label grob (make-bold-markup (make-italic-markup (car lane)))
                                  center 2.35 (- center 4.7) (+ center 4.7))
                    (carmen-label grob (make-fontsize-markup -4 (make-bold-markup (make-sans-markup (cadr lane))))
                                  center 0.78 (- center 4.7) (+ center 4.7))) 0.18)))
         (define (add stencil) (set! ink (ly:stencil-add ink stencil)))
         (for-each (lambda (u v) (add (make-line-stencil 0.087 (car u) (cadr u) (car v) (cadr v))))
                   (drop-right path 1) (cdr path))
         (for-each
          (lambda (t)
            (when (and (> t start) (< t end) (not (caddr (or (assoc t p) '(0 0 #f)))))
              (let* ((xx (x t)) (yy (carmen-at xx path)) (size (if (assoc t bars) 1.0 0.38)))
                (add (make-line-stencil 0.065 xx yy xx (- yy size)))))) ticks)
         (for-each (lambda (pt)
                     (when (caddr pt) (add (ly:stencil-translate diamond (cons (car pt) (cadr pt))))))
                   path)
         (ly:stencil-add ink
          (carmen-captions grob
           (filter-map (lambda (pt)
                         (and (caddr pt) (not (string-null? (caddr pt)))
                              (list (car pt) (+ (cadr pt) 0.7) (caption (caddr pt))))) path)
           (- first 3.4) (+ width 1)))))
     (define labels
       (filter-map
        (lambda (cue)
          (and (on-line? (car cue)) (or (cadr cue) (= (car cue) start))
               (list (x (car cue)) 0 (make-fontsize-markup -2 (make-italic-markup (caddr cue)))))) cues))
     (define heading
       (if (or (null? registration) (not (zero? start))) empty-stencil
           (carmen-label
            grob (make-line-markup
                  (list (make-box-markup (make-fontsize-markup -2 (make-bold-markup (car registration))))
                        (make-bold-markup (make-italic-markup (cadr registration)))
                        (make-fontsize-markup -1 (string-append "  —  " (caddr registration)))))
            (carmen-center grob) 0 0 width)))
     (let* ((ink (stack-stencils Y DOWN 1.35
                   (append (list heading) (map row rows)
                           (if (null? labels) '() (list (carmen-captions grob labels 0.5 width))))))
            (extent (ly:stencil-extent ink Y)))
       (ly:make-stencil (ly:stencil-expr ink) (ly:stencil-extent ink X)
                        (cons (car extent) (+ (cdr extent) 1.8)))))))
