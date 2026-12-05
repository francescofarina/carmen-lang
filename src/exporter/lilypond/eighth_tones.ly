#(define (carmen-eighth-tone-base alteration)
   (/ (round (* 2 alteration)) 2))

% The glyph lookup also runs while LilyPond spaces accidentals in chords.
#(define carmen-eighth-tone-glyphs
   (append
    (map (lambda (step)
           (let ((alteration (/ step 8)))
             (cons alteration (assoc-get (carmen-eighth-tone-base alteration)
                                         standard-alteration-glyph-name-alist))))
         '(-7 -5 -3 -1 1 3 5 7))
    standard-alteration-glyph-name-alist))

#(define (carmen-eighth-tone-accidental grob)
   (let* ((alteration (ly:grob-property grob 'alteration 0))
          (step (* 8 alteration)))
     (if (and (integer? step) (odd? step))
         (let* ((base (carmen-eighth-tone-base alteration))
                (glyph (assoc-get base standard-alteration-glyph-name-alist))
                (label (if (> alteration base) "+25¢" "−25¢"))
                (symbol (make-concat-markup
                         (list (make-musicglyph-markup glyph)
                               (make-hspace-markup 0.14)
                               (make-raise-markup 0.35 (make-fontsize-markup -4 label))))))
           (grob-interpret-markup grob
             (if (ly:grob-property grob 'parenthesized #f)
                 (make-parenthesize-markup symbol)
                 symbol)))
         (ly:accidental-interface::print grob))))

\layout {
  \context { \Staff alterationGlyphs = #carmen-eighth-tone-glyphs }
  \context {
    \Score
    \override Accidental.stencil = #carmen-eighth-tone-accidental
    \override AccidentalCautionary.stencil = #carmen-eighth-tone-accidental
  }
}
