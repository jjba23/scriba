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
;; Artanis hands logging to the application: `(artanis logger)' keeps the
;; procedure every event goes through in its `current-logger' parameter, and
;; `artanis-log' applies that procedure to
;; `(blame-who? status mime #:port #:request #:msg #:meta)'. This module returns
;; a procedure of that shape, so one line in an application moves the
;; framework's access lines, warnings and websocket events onto Scriba's levels,
;; layouts and destinations.
;;
;; Three decisions are worth knowing. The severity comes from the event rather
;; than from a flag the application has to set: a status decides whether the line
;; is info, warning or error, so a logger built at `warning' keeps the 4xx and
;; 5xx lines of a busy server and drops the 2xx ones in the engine. The line is
;; framed here rather than by the framework: artanis messages end with the `~%'
;; its default logger leaves to them, and one event is one line, which is what
;; syslog needs. And nothing here imports artanis, so Scriba keeps its
;; dependency footprint and the adapter is tested without a server; what artanis
;; needs is a procedure, and that is all this module produces.
;;
;; ```mermaid
;; flowchart LR
;;   event["artanis-log 'client 404 'text/html"] --> plugin["make-artanis-logger"]
;;   plugin --> level["status -&gt; level<br/>404 becomes warning"]
;;   level --> ctx["one event-context<br/>client, method, path, status"]
;;   ctx --> sink["the Scriba logger<br/>console, JSON, syslog or file"]
;;
;;   classDef hot fill:#0b1f12,stroke:#39ff14,stroke-width:2px,color:#b6ffbe
;;   class event,plugin,level,ctx,sink hot
;; ```

;;; Code:

(define-module (scriba artanis)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (web request)
  #:use-module (web uri)
  #:use-module (scriba scriba)
  #:use-module ((scriba text)
                #:select (display->string single-line))
  #:use-module ((scriba trace)
                #:select (traceparent->context))
  #:use-module (scriba auto)
  #:export (make-artanis-logger))

;; Every adapter in the process writes through one lock. A program can replace
;; an adapter while the previous one still logs, and one event is two writes to
;; the port; a per-instance lock would let two adapters interleave them. Artanis
;; serves requests from threads rather than forking, so no child inherits the
;; lock held.
(define write-lock
  (make-mutex))

;; The log call of every severity, kept as data so an event selects one instead
;; of the adapter repeating a `case' over the same seven procedures.
(define log-calls
  `((trace unquote log-trace)
    (debug unquote log-debug)
    (info unquote log-info)
    (success unquote log-success)
    (warning unquote log-warning)
    (error unquote log-error)
    (critical unquote log-critical)))

;; The labels artanis raises, mapped to the policy that turns one into a
;; severity. `status' means the status decides; a symbol is the severity
;; itself; ignoring the table is an unknown label, which logs at info.
(define event-policies
  '((client . status) (server . status)
    (websocket . status)
    (warn . warning)
    (status . info)
    (error/continue . error)))

(define (status-level status)
  "Returns the Scriba severity an HTTP @var{status} deserves.

A 2xx or a 3xx is the normal course of a server and logs at @code{info}; a 4xx
is the client's mistake and logs at @code{warning}; a 5xx is the server's and
logs at @code{error}. A missing status - a websocket event after the handshake,
where the close code travelled in the message instead - is a connection that
failed, which @code{warning} describes without waking anyone up."
  (cond
    ((not (number? status))
     'warning)
    ((>= status 500)
     'error)
    ((>= status 400)
     'warning)
    (else 'info)))

(define (event-level blame-who? status)
  "Returns the severity of an artanis event.

Artanis labels events rather than severities: @code{client} and @code{server}
are HTTP exchanges whose status carries the answer, @code{websocket} is a
handshake or a failure that follows one, and @code{warn}, @code{status} and
@code{error/continue} are the three the framework raises itself.

An event this module does not know logs at @code{info} with its label in the
context. Failing loudly there would break a running server over a name, and
artanis master is free to add a label."
  (let ((policy (assq-ref event-policies blame-who?)))
    (cond
      ((not policy)
       'info)
      ((eq? policy
            'status)
       (status-level status))
      (else policy))))

(define (request-client request)
  "Returns the peer address of @var{request}, or @code{#f} without a socket.

Artanis' own logger asks the request's port for the peer, so this does too. A
request built in a test, or served by an engine that hands over no socket, has
no port to ask, and the line simply omits the field rather than guessing at
one."
  (and request
       (and=> (request-port request)
              (lambda (port)
                (false-if-exception (let ((address (getpeername port)))
                                      (inet-ntop (sockaddr:fam address)
                                                 (sockaddr:addr address))))))))

(define (resolve-client client request)
  "Returns the address to log for @var{request}, or @code{#f} when it has none.

@var{client} is the procedure a caller passed to @code{make-artanis-logger}, or
@code{#f}; it is consulted only when there is a request to hand it, and its
@code{#f} answer falls back to the socket's peer. An event that carries no
request - a warning from the rate limiter, a websocket failure after the route
context is gone - has nobody to ask and is logged without a client."
  (and request
       (or (and client
                (client request))
           (request-client request))))

(define (field-names key)
  "Returns the names a context destination renders KEY with.

A text layout displays a key, while JSON writes a symbol's name, so a symbol
whose characters display escapes has both names. Comparing every name keeps a
pair out of a destination that would spell it like one already there."
  (if (symbol? key)
      (list (symbol->string key) (display->string key))
      (list (display->string key))))

(define (same-field? first second)
  "Would a destination spell FIRST and SECOND alike?"
  (any (lambda (name)
         (member name (field-names second)))
       (field-names first)))

(define (field-present? key fields)
  "Is there a pair in FIELDS that a destination would spell as KEY?"
  (any (lambda (pair)
         (same-field? key (car pair)))
       fields))

(define (append-fields context pairs)
  "Returns CONTEXT plus the pairs of PAIRS, keeping the first pair of a key.

A pair whose value is @code{#f} adds nothing: the caller has nothing to say for
that field, and the line is shorter without it. The first owner of a key wins,
where keys a destination would spell alike are one key, so a request's path is
not replaced by metadata spelling it differently and a trace id cannot be
overwritten by an application that also names one."
  (if pairs
      (reverse
       (fold (lambda (pair kept)
               (if (or (not (cdr pair))
                       (field-present? (car pair) kept))
                   kept
                   (cons pair kept)))
             (reverse context) pairs))
      context))

(define (dedupe-fields context)
  "Returns CONTEXT with one pair per name a destination would spell.

The first pair wins, so a console line and a JSON object carry one member per
field even when the application bound both spellings of a key, which the
adapter's own merge cannot see."
  (reverse
   (fold (lambda (pair kept)
           (if (field-present? (car pair) kept)
               kept
               (cons pair kept)))
         '() context)))

(define (event-context blame-who? status mime request client extra meta)
  "Returns the context pairs of an artanis event.

An event describes three things of its own: the request it belongs to - the
client, the method, the path and the query - the response - status and MIME type
- and, for a label this module does not know, the label itself. A field the
event does not carry is left out rather than rendered as a placeholder, which is
what lets a JSON line be grouped by path or counted by status without parsing a
message.

@var{client} is the client address the adapter resolved, or @code{#f} when the
event has none. @var{extra} is the application's context for the request - see
the @code{#:context} and @code{#:trace} arguments of
@code{make-artanis-logger}. @var{meta} is what artanis attached to the event, if
anything: a websocket event carries the client and the path there. Both join at
the end, only for keys the event itself did not describe, so a JSON line has one
@code{path} and not two."
  (let* ((uri (and request
                   (request-uri request)))
         (query (and uri
                     (uri-query uri)))
         (fields `((client . ,client)
                   (method . ,(and request
                                   (request-method request)))
                   (path . ,(and uri
                                 (uri-path uri)))
                   (query . ,(and query
                                  (not (string-null? query))
                                  query))
                   (status . ,(and (number? status)
                                   status))
                   (mime . ,mime)
                   (event . ,(and (not (assq blame-who? event-policies))
                                  blame-who?))))
         ;; Only what this event carries: a #f value means it has none.
         (own (filter cdr fields)))
    (append-fields (append-fields own extra) meta)))

(define (event-message blame-who? status mime request msg)
  "Returns the message of an artanis event, on one line.

The framework's own message wins when it has one; the access line and an error
page have none. The access line is rebuilt as @code{METHOD PATH -> STATUS MIME},
the shape an access log is read in, from the same request the context comes
from. Any other event without a message reads as its label, then the status it
carries, or the word @code{event} when it carries none."
  (define (status-tail status mime)
    (string-append (display->string (or status "-"))
                   (if mime
                       (string-append " " (display->string mime))
                       "")))
  (cond
    (msg
     (if (string? msg)
         (single-line msg)
         (display->string msg)))
    ((eq? blame-who? 'client)
     (let ((uri (and request
                     (request-uri request))))
       (string-append (display->string (or (and request
                                                 (request-method request)) "?"))
                      " "
                      (display->string (or (and uri
                                                (uri-path uri)) "?"))
                      " -> "
                      (status-tail status mime))))
    ((number? status)
     (string-append (display->string blame-who?) " -> "
                    (status-tail status mime)))
    (else
     (string-append (display->string blame-who?) " event"))))

(define* (make-artanis-logger #:key logger client context trace)
  "Returns the procedure @code{(artanis logger)} expects in @code{current-logger}.

Install it once, before the server starts:

@example
(use-modules (artanis logger)
             (scriba artanis))

(current-logger (make-artanis-logger))
@end example

From then on every event artanis routes through its logger goes through Scriba:
the access line of a response, a warning from the rate limiter, a websocket
handshake or failure, and the status and error messages the framework raises
itself. The notes artanis still writes straight to its ports - the `[Client]'
line it prints for every request, the `[EXCEPTION]' and `[SERVER ERROR]' notes
its error handler writes to stderr - never reach the seam and do not move. Each
event is logged at the severity it deserves - see @code{event-level} - and
carries the client address, method, path, query, status and MIME type as
context, plus the metadata artanis attached to it. One event is one line: the
`~%' artanis ends its own messages with is dropped or turned into a space, so
the console gets no blank line and syslog gets one record.

@var{logger} defaults to the logger the program resolves: Scriba's
@code{current-logger} when one was set with @code{set-current-logger!}, and the
auto-configured logger otherwise, built once, on the first event that finds
neither. Building it only then keeps an adapter installable while the program
already has a logger, and keeps an auto-configured file backend from touching
that logger's rotation policy before it is ever used. Following that seam
rather than capturing one logger while the adapter is built is what lets a
@code{SIGHUP} handler change the level of a running server, access lines
included: @code{set-current-logger!} replaces a value that every thread reads on
its next line, while artanis copied its parameter into each worker thread when
the thread was spawned. Pass @var{logger} to pin one backend instead, for a
program that routes the framework's events somewhere of their own.

@var{client} names a procedure that returns the address to log for a request,
for a deployment behind a reverse proxy: the socket's peer is then the proxy,
and the real client is in a header only that proxy should set. The procedure is
applied to the request as artanis got it - Guile's @code{<request>}, whose
@code{request-headers} is a symbol-keyed alist - so the usual value is
@code{(lambda (request) (assq-ref (request-headers request) 'x-real-ip))}. A
header is not read by default, because a header a client chooses is not an
address; a procedure that returns @code{#f} falls back to the peer, and so does
a request without a socket. Only an event that carries a request consults the
procedure: a warning from the rate limiter, or a websocket failure after the
route context is gone, is logged as it would be without one.

@var{context} names a procedure that returns an alist to add to every event that
carries a request: a request id from your proxy, a tenant, the user a middleware
authenticated. It is applied to the request the way @var{client}'s procedure is,
and only when there is one; a key the event already describes is not repeated,
even when the application spells it as a string, because both render to one
name. A pair whose value is @code{#f} adds nothing, and @code{#:meta} still
comes last. A header is client input, so log an id a header carries only when
the proxy in front of the server sets it.

@var{trace} adopts the request's W3C @code{traceparent} header. With
@code{#:trace #t}, a valid header adds @code{trace-id} and @code{parent-id} to
the event's context, and a malformed one adds nothing rather than failing the
request. Handler lines join the access line by binding the same header with
@code{with-traceparent} from @code{(scriba trace)}: the access line names the
trace and the caller's span, which is as far as the framework's log site can
see. Like @var{context}, this believes a header, so enable it behind a proxy
that overwrites @code{traceparent}, not on a server a client reaches directly.

Two arguments of an artanis log call are accepted and put to work rather than
ignored: @code{#:msg} becomes the message and @code{#:meta} joins the context.
@code{#:port} is accepted and ignored, because a Scriba logger already owns its
destination. The line is written under one mutex shared by every adapter in the
process, because artanis serves requests from several threads and one log line
is two writes to the port; artanis does not fork, so no child inherits the lock
held."
  (let ((fallback #f)
        (fallback-lock (make-mutex)))
    (define (resolved-fallback)
      (or fallback
          (with-mutex fallback-lock
                      (unless fallback
                        (set! fallback (scriba-auto-logger)))
                      fallback)))
    (lambda* (blame-who? status
                         mime
                         #:key (port #f)
                         (request #f)
                         (msg #f)
                         (meta #f))
      (let* ((level (event-level blame-who? status))
             (peer (resolve-client client request))
             (extra (and request
                         (append (if trace
                                     (traceparent->context
                                      (assq-ref (request-headers request)
                                                'traceparent))
                                     '())
                                 (or (and context
                                          (context request))
                                     '()))))
             (fields (event-context blame-who? status mime request peer extra
                                    meta))
             (message (event-message blame-who? status mime request msg))
             (resolved (or logger
                           (current-logger)
                           (resolved-fallback)))
             (log-call (assq-ref log-calls level)))
        (with-mutex write-lock
                    (parameterize ((current-log-context
                                    (dedupe-fields
                                     (append-fields fields
                                                    (current-log-context)))))
                      (log-call resolved message)))))))
