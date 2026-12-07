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
;; Coverage for correlation and trace context: the W3C traceparent parser and
;; formatter, the id generators, and what a span binding puts on a line and in
;; `current-trace'. Veritas only collects assertions that sit directly inside a
;; `test' form, so the helpers below return plain values and every check is a
;; single assertion.

(define-module (veritas unit trace-spec)
  #:use-module (veritas veritas)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (scriba scriba)
  #:use-module (scriba console)
  #:use-module (scriba trace)
  #:export (spec))

;;; Helpers

(define header
  "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01")

(define trace-id
  "4bf92f3577b34da6a3ce929d0e0e4736")

(define parent-id
  "00f067aa0ba902b7")

(define (logged thunk)
  "Returns the line THUNK writes through a context-rendering console logger."
  (let ((port (open-output-string)))
    (thunk (scriba-console-logger #:name 'trace
                                  #:out-port port
                                  #:layout '(level message context)))
    (get-output-string port)))

(define (field line key)
  "Returns the value in the [KEY=value] pair of LINE, or #f when it has none."
  (let* ((start (string-contains line (string-append "[" key "=")))
         (end (and start
                   (string-contains line "]" (+ start 1)))))
    (and start end
         (substring line
                    (+ start (string-length key) 2)
                    end))))

(define (occurrences text needle)
  "Returns how often NEEDLE appears in TEXT."
  (let loop ((start 0)
             (count 0))
    (let ((at (string-contains text needle start)))
      (if at
          (loop (+ at 1) (+ count 1))
          count))))

(define (hex-of? value length)
  "Is VALUE LENGTH lowercase hexadecimal digits?"
  (and (string? value)
       (= (string-length value) length)
       (string-every (lambda (char)
                       (or (char<=? #\0 char #\9)
                           (char<=? #\a char #\f)))
                     value)))

(define (facts-of-nested-spans)
  "Returns facts about the span a nested `with-span' opens.

The list is: the trace id is kept, the span id is fresh, the parent names the
outer span, and the line carries one trace id rather than one per binding."
  (let ((outer #f)
        (inner #f)
        (line #f))
    (set! line
          (logged (lambda (log)
                    (with-span
                      (set! outer (current-trace))
                      (with-span (set! inner (current-trace))
                                 (log-info log "inside"))))))
    (list (string=? (assq-ref outer 'trace-id)
                    (assq-ref inner 'trace-id))
          (not (string=? (assq-ref outer 'span-id)
                         (assq-ref inner 'span-id)))
          (string=? (assq-ref inner 'parent-id)
                    (assq-ref outer 'span-id))
          (occurrences line "[trace-id="))))

(define (facts-of-adopted-trace)
  "Returns facts about the span `with-traceparent' opens for HEADER."
  (let ((trace #f)
        (line #f))
    (set! line
          (logged (lambda (log)
                    (with-traceparent header
                                      (set! trace (current-trace))
                                      (log-info log "inside")))))
    (list (string=? (assq-ref trace 'trace-id) trace-id)
          (string=? (assq-ref trace 'parent-id) parent-id)
          (hex-of? (assq-ref trace 'span-id) 16)
          (not (string=? (assq-ref trace 'span-id) parent-id))
          (field line "trace-id"))))

(define (facts-of-string-keyed-trace)
  "Returns the trace-id count and value on a line inside a string-keyed binding."
  (let ((line (logged (lambda (log)
                        (with-log-context '(("trace-id" . "stale"))
                          (with-span
                            (log-info log "inside")))))))
    (list (occurrences line "[trace-id=")
          (field line "trace-id"))))

(define (facts-of-propagated-trace)
  "Returns facts about the header `current-traceparent' renders for HEADER."
  (let ((trace #f)
        (outgoing #f))
    (with-traceparent header
                      (set! trace (current-trace))
                      (set! outgoing (current-traceparent)))
    (let ((parsed (parse-traceparent outgoing)))
      (list (string-prefix? "00-" outgoing)
            (string=? (assq-ref parsed 'trace-id) trace-id)
            (string=? (assq-ref parsed 'parent-id)
                      (assq-ref trace 'span-id))
            (string=? (assq-ref parsed 'flags) "01")))))

;;; Tests

(define (unique-concurrent-span-ids thread-count draws)
  "Returns how many distinct ids THREAD-COUNT threads drawing DRAWS times make."
  (let* ((seen '())
         (lock (make-mutex))
         (threads (map (lambda (n)
                        (call-with-new-thread
                         (lambda ()
                           (let loop ((i 0) (mine '()))
                             (if (= i draws)
                                 (with-mutex lock
                                             (set! seen (append mine seen)))
                                 (loop (+ i 1)
                                       (cons (new-span-id) mine)))))))
                      (iota thread-count))))
    (for-each join-thread threads)
    (length (delete-duplicates seen))))

(define trace-suite
  (suite "Correlation and Trace Context"
         (test "A traceparent carries a trace, the caller's span and flags"
               (assert-equal #:expect
                             `((trace-id . ,trace-id)
                               (parent-id . ,parent-id)
                               (flags . "01"))
                             #:got (parse-traceparent header)
                             #:name
                             "A version 00 header becomes three fields, with the caller's span named parent-id"))

         (test "A header from a later version is not adopted"
               (assert-equal #:expect #f
                             #:got (parse-traceparent
                                    (string-append "01-" (substring header 3)))
                             #:name
                             "Only the version this module can parse is a trace; a newer one is not guessed at"))

         (test "A header with the wrong length is not a trace"
               (assert-equal #:expect #f
                             #:got (parse-traceparent (substring header 0 54))
                             #:name
                             "Version 00 is exactly 55 characters, so a truncated or extended value is rejected"))

         (test "An uppercase header is not a trace"
               (assert-equal #:expect #f
                             #:got (parse-traceparent (string-upcase header))
                             #:name
                             "W3C requires lowercase hexadecimal; an id is opaque, so it is rejected rather than rewritten"))

         (test "An all-zero trace id is not a trace"
               (assert-equal #:expect #f
                             #:got (parse-traceparent
                                    (string-append "00-"
                                                   (make-string 32 #\0)
                                                   "-" parent-id "-01"))
                             #:name
                             "The specification forbids the all-zero id, which is what an unset id would look like"))

         (test "An all-zero parent id is not a trace"
               (assert-equal #:expect #f
                             #:got (parse-traceparent
                                    (string-append "00-" trace-id "-"
                                                   (make-string 16 #\0)
                                                   "-01"))
                             #:name
                             "An absent caller span is not a span, so the header is rejected like any malformed one"))

         (test "A non-hexadecimal field is not a trace"
               (assert-equal #:expect #f
                             #:got (parse-traceparent
                                    (string-append "00-" trace-id "-" parent-id
                                                   "-zz"))
                             #:name
                             "The flags are hexadecimal too, and a parser that accepted anything would log a made-up trace"))

         (test "A value that is not a string is not a trace"
               (assert-equal #:expect #f
                             #:got (parse-traceparent #f)
                             #:name
                             "An absent header contributes nothing instead of raising in a request's path"))

         (test "A trace alist formats as its header"
               (assert-equal #:expect header
                             #:got (format-traceparent
                                    `((trace-id . ,trace-id)
                                      (span-id . ,parent-id)
                                      (flags . "01")))
                             #:name
                             "A trace this module can send renders as a version 00 header"))

         (test "A parsed header is not a trace to forward"
               (assert-false
                (false-if-exception
                 (format-traceparent (parse-traceparent header)))
                #:name
                "The parsed alist names the caller's span; adopting it opens this process's span instead of echoing the caller's"))

         (test "The flags default to sampled"
               (assert-equal #:expect header
                             #:got (format-traceparent
                                    `((trace-id . ,trace-id)
                                      (span-id . ,parent-id)))
                             #:name
                             "A trace with no explicit flags is emitted with the sampled bit set"))

         (test "Formatting an invalid trace raises"
               (assert-equal #:expect #f
                             #:got (false-if-exception
                                    (format-traceparent '((trace-id . "not-hex")
                                                          (span-id . "00f067aa0ba902b7"))))
                             #:name
                             "An id this module would never generate is a programming error, not a malformed header"))

         (test "Generated trace ids are 32 lowercase hex digits"
               (assert-true (hex-of? (new-trace-id) 32)
                            #:name
                            "A trace id satisfies the header grammar by construction"))

         (test "Generated span ids are 16 lowercase hex digits"
               (assert-true (hex-of? (new-span-id) 16)
                            #:name
                            "A span id satisfies the header grammar by construction"))

         (test "Two generated ids are not the same"
               (assert-true (not (string=? (new-trace-id) (new-trace-id)))
                            #:name
                            "The source is seeded per process, so a second id is not the first one repeated"))

         (test "A root span names its trace and span on the line"
               (assert-true
                (let ((line (logged (lambda (log)
                                      (with-span (log-info log "inside"))))))
                  (and (hex-of? (field line "trace-id") 32)
                       (hex-of? (field line "span-id") 16)
                       (not (field line "parent-id"))))
                #:name
                "Without an enclosing span a new trace starts, and its two ids reach the context"))

         (test "A nested span keeps the trace and opens a span below its parent"
               (assert-equal #:expect '(#t #t #t 1)
                             #:got (facts-of-nested-spans)
                             #:name
                             "The trace is one, the span is fresh, the parent is recorded, and the line has one id pair"))

         (test "A user context pair survives a span binding"
               (assert-equal #:expect '("req-1" #t)
                             #:got (let ((line (logged
                                                (lambda (log)
                                                  (with-log-context '((request-id . "req-1"))
                                                                    (with-span
                                                                     (log-info log "inside")))))))
                                     (list (field line "request-id")
                                           (and (field line "trace-id") #t)))
                             #:name
                             "A span replaces the trace fields it owns rather than the whole context"))

         (test "A string-keyed trace is replaced, not kept"
               (assert-equal #:expect '(1 #t)
                             #:got (let ((facts (facts-of-string-keyed-trace)))
                                     (list (car facts)
                                           (and (not (string=? (cadr facts)
                                                               "stale"))
                                                (hex-of? (cadr facts) 32))))
                             #:name
                             "A binding that spells trace-id as a string still names one trace on the line"))

         (test "A span binding unwinds"
               (assert-equal #:expect (list #f '())
                             #:got (begin
                                     (with-span #t)
                                     (list (current-trace)
                                           (current-log-context)))
                             #:name
                             "After the body, no trace is current and no trace field is left in the context"))

         (test "A request's traceparent becomes a span of this process"
               (assert-equal #:expect (list #t #t #t #t trace-id)
                             #:got (facts-of-adopted-trace)
                             #:name
                             "The caller's trace and span are kept as trace and parent, and a new span is opened below"))

         (test "An absent or malformed traceparent leaves the trace alone"
               (assert-equal #:expect (list #f #f #f)
                             #:got (list (with-traceparent #f (current-trace))
                                         (with-traceparent "junk" (current-trace))
                                         (field (logged
                                                 (lambda (log)
                                                   (with-traceparent #f
                                                                     (log-info log "inside"))))
                                                "trace-id"))
                             #:name
                             "Inventing a trace here would name a trace the caller is not in"))

         (test "An unusable header inside a span keeps the enclosing trace"
               (assert-equal #:expect #t
                             #:got (let ((outer #f)
                                         (inner #f))
                                     (with-span
                                      (set! outer (current-trace))
                                      (with-traceparent #f
                                                        (set! inner (current-trace))))
                                     (equal? outer inner))
                             #:name
                             "A header that cannot be adopted is not a reason to drop the trace already in scope"))

         (test "The current trace renders as the next traceparent"
               (assert-equal #:expect '(#t #t #t #t)
                             #:got (facts-of-propagated-trace)
                             #:name
                             "A downstream call sends the trace id and the span it is in, so the trace continues"))

         (test "Threads drawing at once get different ids"
               (assert-equal #:expect 4000
                             #:got (unique-concurrent-span-ids 8 500)
                             #:name
                             "A source shared by handler threads cannot hand two requests the same span id"))

         (test "There is no traceparent without a trace"
               (assert-equal #:expect #f
                             #:got (current-traceparent)
                             #:name
                             "Outside a span there is no header to send, not a header with empty ids"))

         (test "An incoming traceparent becomes boundary context"
               (assert-equal #:expect `((trace-id . ,trace-id)
                                        (parent-id . ,parent-id))
                             #:got (traceparent->context header)
                             #:name
                             "An access line reports the trace and the caller's span, which is all the request carries"))

         (test "A malformed traceparent contributes no boundary context"
               (assert-equal #:expect '()
                             #:got (traceparent->context "junk")
                             #:name
                             "A header that is not a trace leaves the access line without trace fields"))

         (test "An explicit trace binds its ids"
               (assert-equal #:expect (list trace-id parent-id)
                             #:got (let ((line (logged
                                                (lambda (log)
                                                  (with-trace `((trace-id . ,trace-id)
                                                                (span-id . ,parent-id)
                                                                (flags . "01"))
                                                              (log-info log "inside"))))))
                                     (list (field line "trace-id")
                                           (field line "span-id")))
                             #:name
                             "An application that receives ids from somewhere other than a header can bind them as they are"))))

(define (spec)
  (veritas-run trace-suite))
