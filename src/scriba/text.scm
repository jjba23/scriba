;; scriba

;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;; scriba is released under the MIT License.
;;
;; Permission is hereby granted, free of charge, to any person obtaining a copy
;; of this software and associated documentation files (the "Software"), to deal
;; in the Software without restriction, including without limitation the rights
;; to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
;; copies of the Software, and to permit persons to whom the Software is
;; furnished to do so, subject to the following conditions:
;;
;; The above copyright notice and this permission notice shall be included in
;; all copies or substantial portions of the Software.
;;
;; THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND.  See the
;; LICENSE file for the full text.

;;; Commentary:
;;
;; Text helpers shared by the modules that frame or name a value for a
;; destination. `single-line' has one owner: an exception report for syslog and
;; an artanis message for a console or a syslog record are the same problem.
;; `display->string' is the spelling a text layout gives a key, and the modules
;; that decide whether two context keys are the same field - the Artanis adapter
;; and the span binding - compare exactly that. `(scriba layout)' cannot host
;; `single-line' - it imports `(scriba exception)' for the trace rendering, so
;; exception importing layout back would cycle - and neither helper belongs in
;; the trace module. `(scriba scriba)' stays about logging, not about text.

;;; Code:

(define-module (scriba text)
  #:use-module (srfi srfi-13)
  #:export (single-line display->string))

(define (display->string value)
  "Returns VALUE rendered the way `display' would render it.

Strings are returned untouched, so the common case allocates nothing. This is
the spelling a text layout gives a value, so the modules that decide whether two
context keys are the same use it too."
  (if (string? value) value
      (call-with-output-string (lambda (port)
                                 (display value port)))))

(define (single-line text)
  "Returns @var{text} on one line, without surrounding whitespace.

A message that spans several lines - Guile's rendering of a syntax error, for
one - cannot reach a destination that frames one record per line unchanged, and
the whitespace around it is not part of the message either."
  (string-trim-both
   (string-map (lambda (char)
                 (if (or (char=? char #\newline) (char=? char #\return))
                     #\space char))
               text)))
