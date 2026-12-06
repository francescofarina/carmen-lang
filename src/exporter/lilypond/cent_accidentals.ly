#(define (carmen-cent-base alteration)
   (/ (round (* 2 alteration)) 2))

% The glyph lookup also runs while LilyPond spaces accidentals in chords.
#(define carmen-cent-glyphs
   (append
    (map (lambda (cents)
           (let ((alteration (/ cents 200)))
             (cons alteration (assoc-get (carmen-cent-base alteration)
                                         standard-alteration-glyph-name-alist))))
         carmen-cent-alterations)
    standard-alteration-glyph-name-alist))

#(define (carmen-cent-accidental grob)
   (let* ((alteration (ly:grob-property grob 'alteration 0))
          (base (carmen-cent-base alteration)))
     (if (not (= alteration base))
         (let* ((delta (round (* 200 (- alteration base))))
                (glyph (assoc-get base standard-alteration-glyph-name-alist))
                (label (format #f "~a~a¢" (if (> delta 0) "+" "−") (abs delta)))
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
  \context { \Staff alterationGlyphs = #carmen-cent-glyphs }
  \context {
    \Score
    \override Accidental.stencil = #carmen-cent-accidental
    \override AccidentalCautionary.stencil = #carmen-cent-accidental
  }
}
