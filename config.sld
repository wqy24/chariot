#| config.sld -- this file is part of CHARIOT: Curves, Hackability And Restriction-less Instrument Oriented Tracker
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

(define-library (chariot config)
 (import (only (scheme base) define make-parameter))
 (export sample-rate byte-depth big-endian signed output-port)
 (begin
  (define sample-rate (make-parameter 44100))
  (define byte-depth (make-parameter 2))
  (define big-endian (make-parameter #f))
  (define signed (make-parameter #t)))
 (cond-expand
  [(library (rnrs io ports))
   (import (rnrs io ports))
   (begin
    (define output-port (make-parameter (standard-output-port))))]
  [posix
   (import (only (scheme file) open-binary-output-file))
   (begin
    (define output-port (make-parameter (open-binary-output-file "/dev/stdout"))))]
  [else
   (import (only (scheme base) current-output-port))
   (begin
    (define output-port (make-parameter (current-output-port))))]))
