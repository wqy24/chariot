#| inst-utils.sld -- this file is part of CHARIOT: Curves, Hackability And Restriction-less Instrument Oriented Tracker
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

(define-library (chariot inst-utils)
 (import (scheme base) (srfi 158) (wqy24 math))
 (export with-default phase1)
 (begin
  (define (with-default gen d)
   (gmap (lambda (i) (if (procedure? i) d i)) gen))

  (define (phase1 freq sr)
   (gcons* 0
    (gcombine
     (lambda (f prev)
      (let [[next (fmod (+ prev (/ f sr)) 1)]]
       (values next next)))
     0
     (with-default freq 0))))))
