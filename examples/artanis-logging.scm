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
;; A runnable demonstration of Scriba driving artanis' logger. It raises the
;; events artanis raises while it answers a request rather than starting a
;; server, so every line is visible in one run and the install line can be
;; copied into an application unchanged.
;;
;; Run it from the root of this repository, with artanis master on Guile's load
;; path:
;;
;;   guix shell artanis guile-json guile-redis guile-curl -- \
;;     guile -L "$(guix build artanis)/share/guile/site/3.0" -L ./src \
;;           examples/artanis-logging.scm
;;
;; `$(guix build artanis)' is a master build on a Guix that packages master. On
;; one that still ships the 1.3.0 release, build master and point -L at that
;; tree instead: its build step generates artanis/version.scm, and the release
;; has no (artanis logger) module to install into.

;;; Code:

(use-modules (artanis logger)
             (web request)
             (web uri)
             ;; Scriba exports a `current-logger' of its own, and so does
             ;; artanis: select what this file needs, so the parameter this
             ;; file sets stays the framework's.
             ((scriba scriba) #:select (with-log-context))
             (scriba artanis)
             (scriba console))

;; One line installs a logger; every artanis event goes through it from here on.
(current-logger (make-artanis-logger
                 #:logger (scriba-console-logger #:name 'artanis
                                                 #:layout '(level name
                                                                  message
                                                                  context))))

(define (served-request method path)
  "Returns the request artanis hands its logger for METHOD at PATH."
  (build-request (string->uri (string-append "http://localhost" path))
                 #:method method
                 #:port (open-input-string "")))

;; What artanis logs while it answers: the status decides the level.
(artanis-log 'client 200 'text/html #:request (served-request 'GET "/hello"))
(artanis-log 'client 404 'text/html #:request (served-request 'GET "/missing"))
(artanis-log 'client 500 'text/html #:request (served-request 'POST "/orders"))

;; Context bound around the call is on the line. A handler's own binding unwinds
;; before the framework logs the response, so an id on the access line takes a
;; wrapper that logs it inside such a binding, which is this shape. The adapter's
;; #:context option reads such an id from the request instead, without a wrapper.
(with-log-context '((request-id . "req-1234"))
  (artanis-log 'client 200 'text/html #:request (served-request 'GET "/invoices")))

;; The three messages the framework raises itself, at the levels they earn.
(artanis-warn "the pool has ~a connections waiting" 3)
(artanis-status "listening on ~a" 8080)
(artanis-error/continue "a handler raised, the server keeps serving")

;; A websocket event carries its own message and its plugin metadata.
(artanis-log 'websocket 101 #f
             #:msg "Client `203.0.113.7': handshake accepted"
             #:meta '((client . "203.0.113.7") (path . "/ws/chat")))
