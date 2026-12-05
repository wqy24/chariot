#| read.sld -- this file is part of CHARIOT: Curves, Hackability And Restriction-less Instrument Oriented Tracker
 | Copyright (C) 2026 wqy24
 |
 | CHARIOT is free software: you can redistribute it and/or modify
 | it under the terms of the GNU General Public License as published by
 | the Free Software Foundation, either version 3 of the License, or
 | (at your option) any later version.
 |
 | CHARIOT is distributed in the hope that it will be useful,
 | but WITHOUT ANY WARRANTY; without even the implied warranty of
 | MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 | GNU General Public License for more details.
 |
 | You should have received a copy of the GNU General Public License
 | along with CHARIOT. If not, see <https://www.gnu.org/licenses/>.
 |#

(define-library (chariot read)
 (import (scheme base) (scheme read) (srfi 158) (srfi 127) (wqy24 assert) (wqy24 debug) (chariot config) (chariot fool) (chariot curves) (srfi 132) (only (srfi 1) cons*) (srfi 133))
 (export get-curve get-head get-notes)
 (begin
  (define-record-type curve-record-record
   (curve-record processor v1 c1 v2 c2 r)
   curve-record?
   [processor processor]
   [v1 value1]
   [c1 curve1]
   [v2 value2]
   [c2 curve2]
   [r repeats])

  (define (get-curve-record desc proc)
   (let*-values [[[v1 c1 v2 c2 r] (apply values desc)]
                 [[front end] (if (> v1 v2) (values 1 0) (values 0 1))]]
    (curve-record
     proc
     v1
     `((0 . ,front) ,@c1 (1 . ,end))
     v2
     `((0 . ,end) ,@c2 (1 . ,front))
     r)))

  (define (get-head head1 head2)
   (append head1 head2))

  (define (get-notes ticks head)
   (define step (/ (cdr (assq 'tempo head)) (sample-rate)))
   (define remaining-ticks ticks)
   (define current-notes '())
   (define have-tick? #f)
   (define cstep 0)
   (define (load-tick!)
    (if (null? remaining-ticks)
     #f
     (begin
      (set! current-notes (list-sort (lambda (a b) (<= (car a) (car b))) (car remaining-ticks)))
      (set! remaining-ticks (cdr remaining-ticks))
      (set! have-tick? #t)
      #t)))
   (when (> step 1) (error "Too fast (tempo larger than sample rate)" (cdr (assq 'tempo head))))
   (generator->lseq
    (lambda ()
     (unless have-tick? (load-tick!))
     (if (not have-tick?)
      (eof-object)
      (let [[result
             (if (and (pair? current-notes) (>= cstep (caar current-notes)))
              (let [[event (car current-notes)]]
               (set! current-notes (cdr current-notes))
               event)
              #f)]]
       (let [[next-step (+ cstep step)]]
        (if (>= next-step 1)
         (begin
          (set! cstep (- next-step 1))
          (set! have-tick? #f))
         (set! cstep next-step)))
       result)))))

  (define (curve-length name notes)
   (assert notes pair? "Notes should starts with a note start")
   (let loop [[len 1] [nnotes (lseq-cdr notes)]]
    (cond
     [(null? nnotes) len]
     [(not (lseq-car nnotes)) (loop (+ len 1) (lseq-cdr nnotes))]
     [(and (eq? name 'freq) (cadr (lseq-car nnotes))) len]
     [(assv name (cddr (lseq-car nnotes))) len]
     [else (loop (+ len 1) (lseq-cdr nnotes))])))

  (define (expt-proc higher lower v)
   (* lower (expt (/ higher lower) v)))

  (define (linear-proc higher lower v)
   (+ lower (* (- higher lower) v)))

  (define (points->curve pts len proc higher lower)
   (assert pts (lambda (p) (<= (length p) 6)) "Too many control points")
   (let loop [[apps (- 6 (length pts))] [p pts]]
    (if (zero? apps)
     (gmap (lambda (v) (proc higher lower v))
      (apply bezier len p))
     (loop (- apps 1) (cons* (car p) (cadr p) (cdr p))))))

  (define (curve-record->curve record len)
   (define lens
    (let loop [[c-lens '()] [rlen len] [c-rep (- (repeats record) 1)]]
     (if (zero? c-rep)
      (cons rlen c-lens)
      (let [[clen (truncate (/ len (repeats record)))]]
       (loop (cons clen c-lens) (- rlen clen) (- c-rep 1))))))
   (let*-values [[[v1 v2] (values (value1 record) (value2 record))]
                 [[higher lower] (if (> v1 v2) (values v1 v2) (values v2 v1))]]
    (let [[remaining lens] [curver curve1] [current (generator)]]
     (define (next)
      (let [[value (current)]]
       (if (not (eof-object? value))
        value
        (if (null? remaining)
         (eof-object)
         (let [[segment (points->curve (curver record) (car remaining) (processor record) higher lower)]]
          (set! remaining (cdr remaining))
          (set! curver (if (eq? curver curve1) curve2 curve1))
          (set! current segment)
          (next))))))
     next)))

  (define (curve desc proc len)
   (curve-record->curve (get-curve-record desc proc) len))

  (define (get-curve name notes head)
   (define cnotes notes)
   (define c-curve #f)
   (define scales (cdr (assq 'scales head)))
   (define (start-curve event)
    (if (eq? name 'freq)
     (let [[len (curve-length name cnotes)]
           [tone (cadr event)]]
      (cond
       [(vector? tone) (constant-line len (notevector->freq tone scales))]
       [(pair? tone)
        (curve
         (map (lambda (x) (if (vector? x) (notevector->freq x scales) x)) tone)
         expt-proc
         len)]
       [else (generator 0)]))
     (let [[flagpair (assv name (cddr event))]]
      (and flagpair
       (let [[len (curve-length name cnotes)]
             [flagval (cdr flagpair)]]
        (cond
         [(pair? flagval) (curve flagval linear-proc len)]
         [(number? flagval) (constant-line len flagval)]
         [else (generator flagval)]))))))
   (define (g)
    (cond
     [(null? cnotes) (eof-object)]
     [c-curve
      (let [[value (c-curve)]]
       (if (eof-object? value)
        (begin (set! c-curve #f) (g))
        (begin
         (set! cnotes (lseq-cdr cnotes))
         value)))]
     [else
      (let [[event (lseq-car cnotes)]]
       (if event
        (let [[next-curve (start-curve event)]]
         (if next-curve
          (begin (set! c-curve next-curve) (g))
          (begin
           (set! cnotes (lseq-cdr cnotes))
           (lambda args #f))))
        (begin
         (set! cnotes (lseq-cdr cnotes))
         (lambda args #f))))]))
   g)))
