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
;; Correlation and trace context, independent of any web framework. A log line
;; is worth more when it can be joined to the other lines of the same request,
;; and the W3C Trace Context header `traceparent' is how a trace travels between
;; services: `00-<32 hex trace-id>-<16 hex parent-id>-<2 hex flags>'. This
;; module parses and formats that header, generates ids that satisfy it, and
;; binds the current trace into Scriba's log context, so every line written
;; inside `with-trace', `with-span' or `with-traceparent' carries `trace-id',
;; `span-id' and, where there is one, `parent-id'.
;;
;; Nothing here imports a web framework or a logging backend: a header is a
;; string, a trace is an alist, and binding it is `parameterize'. A framework
;; adapter can therefore adopt a request's trace without more than the header,
;; and an application whose requests carry no trace can still open a span of
;; its own. The ids are random enough to be unique, not secrets: they are
;; written to every log line by design.
;;
;; ```mermaid
;; flowchart LR
;;   header["traceparent: 00-trace-parent-flags"] --> parse["parse-traceparent"]
;;   parse --> adopt["with-traceparent<br/>new span, same trace"]
;;   root["with-span<br/>a root when there is none"] --> adopt
;;   adopt --> logs["lines inside<br/>trace-id, span-id, parent-id"]
;;   adopt --> out["current-traceparent<br/>for the next service"]
;;
;;   classDef hot fill:#0b1f12,stroke:#39ff14,stroke-width:2px,color:#b6ffbe
;;   class header,parse,adopt,root,logs,out hot
;; ```

;;; Code:

(define-module (scriba trace)
  #:use-module (ice-9 atomic)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module ((srfi srfi-27)
                #:select (make-random-source random-source-pseudo-randomize!
                                              random-source-make-integers))
  #:use-module (scriba scriba)
  #:use-module ((scriba text)
                #:select (display->string))
  #:export (parse-traceparent format-traceparent
                              new-trace-id new-span-id
                              traceparent->context
                              current-trace current-traceparent
                              call-with-trace with-trace
                              call-with-span with-span
                              call-with-traceparent with-traceparent))

;; The context keys this module owns, as every layout renders them. A symbol, a
;; string or a number that displays alike names one field, so a pair bound
;; outside with another spelling is replaced rather than kept next to the
;; symbol-keyed trace fields. A nested span replaces them instead of appending a
;; second copy: one line names one trace and one span.
(define trace-keys '("trace-id" "span-id" "parent-id"))

(define (trace-key? key)
  (member (display->string key) trace-keys))

;; A private source per thread, so drawing an id never perturbs a program's own
;; random sequence and concurrent draws share no state to serialize. These ids
;; join lines, they do not guard anything.
(define %random-state
  (make-parameter #f))

;; Seeds created in the same microsecond still have to differ, so each new
;; source takes the next number as well.
(define %seed-counter
  (make-atomic-box 0))

(define (next-seed)
  (let loop ()
    (let ((old (atomic-box-ref %seed-counter)))
      (if (eqv? old
                (atomic-box-compare-and-swap! %seed-counter old (+ old 1)))
          (+ old 1)
          (loop)))))

;; The value remembers the process and thread it belongs to. A forked worker
;; inherits only the calling thread's value, and a new thread inherits its
;; parent's, so a draw that finds another owner seeds its own source instead of
;; repeating a sequence - no lock, and no lock a fork could leave held.
(define (seeded-state)
  (let ((source (make-random-source))
        (now (gettimeofday)))
    (random-source-pseudo-randomize! source (car now)
                                     (+ (cdr now) (* (getpid) 7919)
                                        (next-seed)))
    (cons (cons (getpid) (current-thread))
          (random-source-make-integers source))))

(define (random-state)
  (let ((state (%random-state)))
    (if (and state
             (eqv? (car (car state)) (getpid))
             (eq? (cdr (car state)) (current-thread)))
        state
        (let ((state (seeded-state)))
          (%random-state state)
          state))))

(define (draw-integer bound)
  ((cdr (random-state)) bound))

(define (hex-digit? char)
  (or (char<=? #\0 char #\9)
      (char<=? #\a char #\f)))

(define (hex-string? text length)
  (and (string? text)
       (= (string-length text) length)
       (string-every hex-digit? text)))

(define (zero-string? text)
  (string-every (lambda (char) (char=? char #\0)) text))

(define (random-hex-string length)
  (let loop ((number (draw-integer (expt 16 length))))
    (if (zero? number)
        (loop (draw-integer (expt 16 length)))
        (string-pad (number->string number 16) length #\0))))

(define (new-trace-id)
  "Returns a fresh W3C trace id: 32 lowercase hexadecimal digits.

The id is drawn from a private random source per thread, so concurrent handlers
cannot be handed the same number, and a forked worker seeds its own source
instead of repeating its parent's sequence. It identifies a trace, not a
caller: it is safe to log and must not be treated as a secret."
  (random-hex-string 32))

(define (new-span-id)
  "Returns a fresh W3C span id: 16 lowercase hexadecimal digits."
  (random-hex-string 16))

(define (parse-traceparent value)
  "Returns the trace context in a W3C @code{traceparent} @var{value}, or @code{#f}.

A version 00 header is exactly
@code{00-<32 hex trace id>-<16 hex parent id>-<2 hex flags>}: lowercase
hexadecimal, with neither id all zeroes. Anything else - another version, a
different length, uppercase, a zero id, a value that is not a string - is not a
trace, and the answer is @code{#f} rather than an exception, because this is
where an untrusted request header arrives.

The second id is the caller's span, so the alist names it @code{parent-id};
@code{with-traceparent} opens a span of this process below it."
  (and (string? value)
       (= (string-length value) 55)
       (string=? (substring value 0 2) "00")
       (char=? (string-ref value 2) #\-)
       (char=? (string-ref value 35) #\-)
       (char=? (string-ref value 52) #\-)
       (let ((trace-id (substring value 3 35))
             (parent-id (substring value 36 52))
             (flags (substring value 53 55)))
         (and (hex-string? trace-id 32)
              (not (zero-string? trace-id))
              (hex-string? parent-id 16)
              (not (zero-string? parent-id))
              (hex-string? flags 2)
              `((trace-id . ,trace-id)
                (parent-id . ,parent-id)
                (flags . ,flags))))))

(define (format-traceparent trace)
  "Returns the @code{traceparent} header value for @var{trace}, a version 00 one.

@var{trace} is an alist with a 32-hex @code{trace-id}, a 16-hex @code{span-id}
and an optional 2-hex @code{flags}, which defaults to @code{01} (sampled). The
ids are validated and an invalid one is a programming error, not a malformed
header, so it raises instead of returning @code{#f}. A parsed header names the
caller's span as @code{parent-id} rather than @code{span-id}: adopt it with
@code{with-traceparent}, which opens a span of this process, instead of
formatting it back."
  (let ((trace-id (assq-ref trace 'trace-id))
        (span-id (assq-ref trace 'span-id))
        (flags (or (assq-ref trace 'flags) "01")))
    (unless (and (hex-string? trace-id 32)
                 (not (zero-string? trace-id)))
      (error "Scriba: a traceparent needs a 32-hex trace-id that is not all zeroes, got"
             trace-id))
    (unless (and (hex-string? span-id 16)
                 (not (zero-string? span-id)))
      (error "Scriba: a traceparent needs a 16-hex span-id that is not all zeroes, got"
             span-id))
    (unless (hex-string? flags 2)
      (error "Scriba: a traceparent needs a 2-hex flags field, got"
             flags))
    (string-append "00-" trace-id "-" span-id "-" flags)))

(define current-trace
  (make-parameter #f))

(define (trace-fields trace)
  "Returns the context pairs @var{trace} contributes to a line, in order."
  (if trace
      (filter (lambda (pair)
                (and pair (cdr pair)))
              (list (assq 'trace-id trace)
                    (assq 'span-id trace)
                    (assq 'parent-id trace)))
      '()))

(define (call-with-trace trace thunk)
  "Calls @var{thunk} with @var{trace} current and in every line's context.

@var{trace} is the alist @code{current-trace} holds: @code{trace-id} and
@code{span-id} are logged, @code{parent-id} too when there is one, and
@code{flags} travels in the header for the next service. The trace fields
replace the ones an enclosing binding added, so a nested span has one id pair on
the line rather than two. A header parsed by @code{parse-traceparent} is not an
argument for this function: it names the caller's span as @code{parent-id} and
has no @code{span-id}, so adopt it with @code{with-traceparent}, which opens a
span of this process."
  (parameterize ((current-trace trace)
                 (current-log-context
                  (append (trace-fields trace)
                          (remove (lambda (pair)
                                    (trace-key? (car pair)))
                                  (current-log-context)))))
    (thunk)))

(define-syntax-rule (with-trace trace body ...)
  "Calls BODY with TRACE current and in every line's context."
  (call-with-trace trace (lambda () body ...)))

(define (call-with-span thunk)
  "Calls @var{thunk} inside a span, opening a trace when there is none.

Below another span the trace id is kept, a fresh span id is opened and the
parent span is recorded. Without one, a root trace is started: a new trace id,
a new span id and the sampled flag."
  (let* ((parent (current-trace))
         (trace (if parent
                    (append (list (cons 'trace-id (assq-ref parent 'trace-id))
                                  (cons 'span-id (new-span-id))
                                  (cons 'flags (or (assq-ref parent 'flags) "01")))
                            (list (cons 'parent-id (assq-ref parent 'span-id))))
                    (list (cons 'trace-id (new-trace-id))
                          (cons 'span-id (new-span-id))
                          (cons 'flags "01")))))
    (call-with-trace trace thunk)))

(define-syntax-rule (with-span body ...)
  "Calls BODY inside a span, opening a trace when there is none."
  (call-with-span (lambda () body ...)))

(define (call-with-traceparent value thunk)
  "Calls @var{thunk} inside a span adopted from a @code{traceparent} @var{value}.

A valid header keeps its trace id and flags, records its parent span and opens
a fresh span id for this process. A header that is absent or unusable - the
caller sent none, or sent something malformed - leaves the current trace as it
was and calls @var{thunk} without adopting anything, because inventing a trace
id here is not the same trace the caller is in."
  (let ((incoming (parse-traceparent value)))
    (if (not incoming)
        (thunk)
        (call-with-trace (list (cons 'trace-id (assq-ref incoming 'trace-id))
                               (cons 'span-id (new-span-id))
                               (cons 'flags (assq-ref incoming 'flags))
                               (cons 'parent-id (assq-ref incoming 'parent-id)))
                         thunk))))

(define-syntax-rule (with-traceparent value body ...)
  "Calls BODY inside a span adopted from the traceparent VALUE."
  (call-with-traceparent value (lambda () body ...)))

(define (traceparent->context value)
  "Returns the context pairs an incoming @code{traceparent} @var{value} adds.

For a line at a request's boundary, such as a server's access line, the trace
id and the caller's span are what can be reported: this process has not opened a
span for the request there. A malformed or absent header contributes nothing."
  (let ((incoming (parse-traceparent value)))
    (if incoming
        (list (assq 'trace-id incoming)
              (assq 'parent-id incoming))
        '())))

(define (current-traceparent)
  "Returns the @code{traceparent} header value for the current trace, or @code{#f}.

Send it to the next service so the trace continues there; without a current
trace there is nothing to send."
  (let ((trace (current-trace)))
    (and trace (format-traceparent trace))))
