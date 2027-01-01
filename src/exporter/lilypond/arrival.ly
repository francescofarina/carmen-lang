% A terminal barline has no following note column for a dynamic.
#(define (carmen-arrival level)
   (lambda (grob)
     (let ((wedge (ly:hairpin::print grob)))
       (if (not-last-broken-spanner? grob)
           wedge
           (ly:stencil-combine-at-edge
            wedge X RIGHT
            (ly:stencil-translate-axis
             (grob-interpret-markup grob (markup #:dynamic level)) -0.6 Y)
            0.5)))))
