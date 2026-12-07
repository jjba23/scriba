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
;;   level --> ctx["request -&gt; context<br/>client, method, path, status"]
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
  #:use-module ((scriba layout)
                #:select (display->string))
  #:use-module ((scriba text)
                #:select (single-line))
  #:use-module (scriba auto)
  #:export (make-artanis-logger))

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

(define (request-context request client)
  "Returns the context pairs the request of an artanis event contributes.

@var{client} is the peer address the adapter resolved, or @code{#f} when it has
none. The fields the framework's default logger printed as an access block -
the peer, the method, the path, the query - become separate keys, which is what
lets a JSON line be grouped by path or counted by status without parsing a
message. A field the request does not carry is left out instead of rendered as
a placeholder."
  (if (not request)
      '()
      (let* ((uri (request-uri request))
             (method (request-method request))
             (path (and uri
                        (uri-path uri)))
             (query (and uri
                         (uri-query uri))))
        `(,@(if client
                `((client unquote client))
                '()) ,@(if method
                           `((method unquote method))
                           '())
          ,@(if path
                `((path unquote path))
                '())
          ,@(if (and query
                     (not (string-null? query)))
                `((query unquote query))
                '())))))

(define (status-context status mime)
  "Returns the context pairs a status and a @var{mime} type contribute.

Both are optional: a websocket failure has no status and no MIME, and a
handshake carries a status but no MIME."
  `(,@(if (number? status)
          `((status unquote status))
          '()) ,@(if mime
                     `((mime unquote mime))
                     '())))

(define (event-label-context blame-who?)
  "Returns the context pair that names an event this module does not know.

Artanis master is free to add a label, and recording it keeps such a line
useful without turning a running server into a crash."
  (if (assq blame-who? event-policies)
      '()
      `((event unquote blame-who?))))

(define (with-meta context meta)
  "Returns @var{context} extended with the pairs of @var{meta} it does not name.

Artanis passes a plugin's metadata as an alist - a websocket event carries the
client address and the path - and only the keys the event did not already
describe are added, so a JSON line has one @code{path} and not two."
  (if (not meta) context
      (append context
              (remove (lambda (pair)
                        (assoc (car pair) context)) meta))))

(define (access-message method path status mime)
  "Returns @code{METHOD PATH -> STATUS MIME}, leaving out what is missing."
  (string-append (display->string (or method "?"))
                 " "
                 (display->string (or path "?"))
                 " -> "
                 (display->string (or status "-"))
                 (if mime
                     (string-append " "
                                    (display->string mime)) "")))

(define (event-message blame-who? status mime request msg)
  "Returns the message of an artanis event, on one line.

The framework's own message wins when it has one, which is every event except
the HTTP access line. That line is rebuilt as @code{METHOD PATH -> STATUS MIME}
- the shape an access log is read in - from the same request the context comes
from."
  (cond
    ((not msg)
     (if (eq? blame-who?
              'client)
         (let ((uri (and request
                         (request-uri request))))
           (access-message (and request
                                (request-method request))
                           (and uri
                                (uri-path uri)) status mime))
         (if (number? status)
             (string-append (display->string blame-who?) " -> "
                            (display->string status)
                            (if mime
                                (string-append " "
                                               (display->string mime)) ""))
             (string-append (display->string blame-who?) " event"))))
    ((string? msg)
     (single-line msg))
    (else (display->string msg))))

(define* (make-artanis-logger #:key logger client)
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
line it prints for every request, the page it renders for an exception - never
reach the seam and do not move. Each one is logged at
the severity its event deserves - see @code{event-level} - and carries the
request's peer, method, path, query, status and MIME type as context, plus the
metadata artanis attached to it. One event is one line: the `~%' artanis ends
its own messages with is dropped or turned into a space, so the console gets no
blank line and syslog gets one record.

@var{logger} defaults to the logger the program resolves: Scriba's
@code{current-logger} when one was set with @code{set-current-logger!}, and the
auto-configured logger otherwise, built once when the adapter is built.
Following that seam rather than capturing one logger while the adapter is built
is what lets a @code{SIGHUP} handler change the level of a running server,
access lines included: @code{set-current-logger!} replaces a value that every
thread reads on its next line, while artanis copied its parameter into each
worker thread when the thread was spawned. Pass @var{logger} to pin one backend
instead, for a program that routes the framework's events somewhere of their
own.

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

Two arguments of an artanis log call are accepted and put to work rather than
ignored: @code{#:msg} becomes the message and @code{#:meta} joins the context.
@code{#:port} is accepted and ignored, because a Scriba logger already owns its
destination. The line is written under the adapter's own mutex, because artanis
serves requests from several threads and one log line is two writes to the port."
  (let ((fallback (and (not logger)
                       (scriba-auto-logger)))
        (lock (make-mutex)))
    (lambda* (blame-who? status
                         mime
                         #:key (port #f)
                         (request #f)
                         (msg #f)
                         (meta #f))
      (let* ((level (event-level blame-who? status))
             (peer (resolve-client client request))
             (context (with-meta (append (request-context request peer)
                                         (status-context status mime)
                                         (event-label-context blame-who?))
                                 meta))
             (message (event-message blame-who? status mime request msg))
             (resolved (or logger
                           (current-logger) fallback))
             (log-call (assq-ref log-calls level)))
        (with-mutex lock
                    (with-log-context context
                                      (log-call resolved message)))))))
