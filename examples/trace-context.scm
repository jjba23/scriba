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
;; A runnable tour of correlation and trace context: what a caller's
;; `traceparent' carries, what a boundary line can report, and how a handler
;; continues the trace so its own lines and the framework's can be joined.
;;
;; Run it from the repository root:
;;
;;   guile -L ./src examples/trace-context.scm
;;
;; The trace id and the caller's span come from the header and are the same on
;; every run; the span ids this process opens are new each time.

;;; Code:

(use-modules (scriba scriba)
             (scriba console)
             (scriba trace))

;; The layout names the logger and the context, which is where the ids live.
(define log
  (scriba-console-logger #:name 'orders
                         #:layout '(level name message context)))

;; What a caller or a reverse proxy sends: version 00, the trace id, the
;; caller's span id, and the sampled flag.
(define incoming
  "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01")

(display "A caller sends:\n")
(display (format #f "  traceparent: ~a~%" incoming))

(display "\nParsed, it names the trace and the caller's span:\n")
(display (format #f "  ~s~%" (parse-traceparent incoming)))

(display "\nAn access line at the boundary can carry this much:\n")
(display (format #f "  ~s~%" (traceparent->context incoming)))

(display "\nA handler continues the trace and opens its own span:\n")
(with-traceparent incoming
  (log-info log "handling the order")
  ;; A nested span keeps the trace id and opens a child below the handler's
  ;; span, which is what makes a slow call visible without a second trace.
  (with-span
    (log-info log "charging the card"))
  (display (format #f "  the next service receives: ~a~%"
                   (current-traceparent))))

(display "\nOutside a trace, the next hop has no header:\n")
(display (format #f "  ~s~%" (current-traceparent)))
