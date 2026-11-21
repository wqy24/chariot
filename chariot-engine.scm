#| chariot-engine.scm -- this file is part of CHARIOT: Curves, Hackability And Restriction-less Instrument Oriented Tracker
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

(import (scheme base) (scheme cxr) (scheme read) (wqy24 vlws) (chariot config) (chariot read) (chariot render) (chariot codec) (wqy24 debug) (scheme file) (srfi 133))

(define module (read))

(define output-conf (read))

(define vector-size 200) ;; For gosh

(define-syntax init-param
 (syntax-rules ()
  [(_ conf [item ...] body ...)
   (let [[c conf]]
    (parameterize
     [[item (cond [(assq 'item c) => cdr] [else (item)])]
       ...]
     body ...))]))

(init-param output-conf [sample-rate byte-depth big-endian signed]
 (define channels
  (let [[data (cdr (assq 'channels module))]]
   (map (lambda (d) (let ([head (append (car d) module)])
                     (cons head (get-notes (cdr d) head)))) data)))

 (let again [[command (read)]]
  (case (car command)
   [[play]
    (let loop [[audio-stream
                (stream-drop
                 (merge-channels
                  (map (lambda (c) (render-channel c (cadr command))) channels)
                  (map (lambda (c) (cdr (assq 'volume (car c)))) channels)) (cadr command))]
               [remain-samples (caddr command)]]
     (if (< remain-samples vector-size)
      (write-bytevector (codec (list->vector (stream->list remain-samples audio-stream))) (output-port))
      (begin
       (write-bytevector (codec (list->vector (stream->list vector-size audio-stream))) (output-port))
       (loop (stream-drop audio-stream vector-size) (- remain-samples vector-size)))))
     (again (read))]
   [[play-all]
    (let loop [[audio-stream
                (merge-channels
                 (map (lambda (c) (render-channel c 0)) channels)
                 (map (lambda (c) (cdr (assq 'volume (car c)))) channels))]]
     (define chunk (list->vector (stream->list vector-size audio-stream)))
     (write-bytevector (codec chunk) (output-port))
     (if (= (vector-length chunk) vector-size)
      (loop (stream-drop audio-stream vector-size))))
    (again (read))]
   [[tmp-set]
    (let [[p (assq (cadr command) module)]]
     (if p
      (set-cdr! p (caddr command))
      (set! module (cons (cons (cadr command) (caddr command)) module))))
    (again (read))]
   [[exit] 0])))
