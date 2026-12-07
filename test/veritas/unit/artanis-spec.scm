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

;; The events here are the ones artanis raises, written with the arguments the
;; framework passes: `(blame-who? status mime #:request #:msg #:meta)'. The
;; adapter is a plain procedure, so the suite does not need artanis installed;
;; what it verifies is the contract the framework documents.

(define-module (veritas unit artanis-spec)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (web request)
  #:use-module (web uri)
  #:use-module (veritas veritas)
  #:use-module (scriba scriba)
  #:use-module (scriba console)
  #:use-module (scriba json)
  #:use-module (scriba syslog)
  #:use-module (scriba artanis)
  #:use-module (scriba trace)
  #:export (spec))

(define (console-into port level)
  (scriba-console-logger #:name 'artanis
                         #:out-port port
                         #:level level
                         #:layout '(level name message context)))

(define traceparent-header
  "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01")

(define* (request method path #:key (headers '()))
  "Returns the request artanis would hand a logger for PATH, with HEADERS.

A method that carries a body needs a port to read it from, even when the body
is empty, so every request is built with one; it is not a socket, which is why
these lines name no peer."
  (build-request (string->uri (string-append "http://localhost" path))
                 #:method method
                 #:headers headers
                 #:port (open-input-string "")))

(define (with-environment variable value thunk)
  "Runs THUNK with VARIABLE set to VALUE, restoring the previous value."
  (let ((saved (getenv variable)))
    (dynamic-wind
        (lambda () (setenv variable value))
        thunk
        (lambda () (if saved
                       (setenv variable saved)
                       (unsetenv variable))))))

(define (line-written-by level call)
  "Returns the line CALL writes through a console logger at LEVEL.

CALL receives the artanis logger the adapter builds, the way artanis receives
the one in `current-logger'."
  (let ((port (open-output-string)))
    (call (make-artanis-logger #:logger (console-into port level)))
    (get-output-string port)))

(define (line-written-with options level call)
  "Returns the line CALL writes with a console logger built with OPTIONS."
  (let ((port (open-output-string)))
    (call (apply make-artanis-logger
                 #:logger (console-into port level)
                 options))
    (get-output-string port)))

(define (occurrences needle text)
  "Returns how many times NEEDLE appears in TEXT."
  (let loop ((start 0) (count 0))
    (let ((at (string-contains text needle start)))
      (if at
          (loop (+ at (string-length needle)) (+ count 1))
          count))))

(define (trace-key-counts line)
  "Returns how many trace-id, span-id and parent-id fields LINE carries."
  (list (occurrences "[trace-id=" line)
        (occurrences "[span-id=" line)
        (occurrences "[parent-id=" line)))

(define (raw-json-written-by level call)
  "Returns the JSON line CALL logged, before it is parsed."
  (let ((port (open-output-string)))
    (call (make-artanis-logger
           #:logger (scriba-json-logger #:level level
                                        #:out-port port
                                        #:layout '(level message context))))
    (get-output-string port)))

(define (json-written-by level call)
  "Returns what CALL logged, parsed from the JSON line it wrote."
  (json-string->scm (raw-json-written-by level call)))

(define (syslog-written-by call)
  "Returns the syslog record CALL wrote."
  (let ((port (open-output-string)))
    (call (make-artanis-logger #:logger (scriba-syslog-logger #:out-port port)))
    (get-output-string port)))

(define (newline-count text)
  "Returns how many lines TEXT spans."
  (count (lambda (char) (char=? char #\newline)) (string->list text)))

(define (call-with-client-request thunk)
  "Calls THUNK with a request whose port is a connected socket.

A request built with `build-request' alone has no port, so it has no peer to
report; this one has both, which is what a request served by artanis carries."
  (let ((listener (socket PF_INET SOCK_STREAM 0))
        (peer (socket PF_INET SOCK_STREAM 0)))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (setsockopt listener SOL_SOCKET SO_REUSEADDR 1)
        (bind listener AF_INET (inet-pton AF_INET "127.0.0.1") 0)
        (listen listener 1)
        (connect peer AF_INET (inet-pton AF_INET "127.0.0.1")
                 (sockaddr:port (getsockname listener)))
        (let ((accepted (car (accept listener))))
          (dynamic-wind
            (lambda () #t)
            (lambda ()
              (thunk (build-request (string->uri "http://localhost/hello")
                                    #:method 'GET
                                    #:port accepted)))
            (lambda () (close-port accepted)))))
      (lambda ()
        (close-port peer)
        (close-port listener)))))

;; The adapter resolves current-logger and its fallback reads SCRIBA_*: each is
;; one value for the whole process, so the cases run one at a time.
(define artanis-suite
  (suite "Artanis Logger Adapter"
         #:concurrent? #f
         (test "An access line carries the request and logs at info"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'client 200
                                                           'text/html
                                                           #:request (request 'GET
                                                                              "/hello"))))
                             #:name
                             "A 2xx response is an info line whose message is an access log line"))

         (test "A client error logs at warning"
               (assert-equal #:expect
                             (string-append "[WARNING] [artanis] GET /missing -> 404 text/html"
                                            " [method=GET] [path=/missing] [status=404]"
                                            " [mime=text/html]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'client 404
                                                           'text/html
                                                           #:request (request 'GET
                                                                              "/missing"))))
                             #:name
                             "A 4xx response is raised to warning, so a quiet logger keeps it"))

         (test "A server error logs at error"
               (assert-equal #:expect
                             (string-append "[ERROR] [artanis] POST /orders -> 500 text/html"
                                            " [method=POST] [path=/orders] [status=500]"
                                            " [mime=text/html]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'client 500
                                                           'text/html
                                                           #:request (request 'POST
                                                                              "/orders"))))
                             #:name
                             "A 5xx response is raised to error, the severity an operator acts on"))

         (test "A warning logger writes no 2xx access line"
               (assert-equal #:expect ""
                             #:got (line-written-by 'warning
                                                    (lambda (log)
                                                      (log 'client 200
                                                           'text/html
                                                           #:request (request 'GET
                                                                              "/hello"))))
                             #:name
                             "A quiet logger drops the line, though the adapter built it before handing it over"))

         (test "A websocket failure logs at warning with its metadata"
               (assert-equal #:expect
                             "[WARNING] [artanis] Client `1.2.3.4': failed with close code 1001 [client=1.2.3.4] [path=/ws]\n"
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'websocket #f #f
                                                           #:msg "Client `1.2.3.4': failed with close code 1001"
                                                           #:meta '((client
                                                                     . "1.2.3.4")
                                                                    (path
                                                                     . "/ws")))))
                             #:name
                             "An event after the handshake, which carries no status, is a warning carrying the plugin metadata"))

         (test "A websocket handshake logs at info"
               (assert-equal #:expect "[INFO] [artanis] accepted [status=101]\n"
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'websocket 101 #f
                                                           #:msg "accepted")))
                             #:name
                             "A 101 handshake is the normal course of a websocket and logs at info"))

         (test "Each framework message logs at its own level"
               (assert-equal #:expect
                             (string-append "[WARNING] [artanis] pool exhausted\n"
                                            "[INFO] [artanis] listening on 8080\n"
                                            "[ERROR] [artanis] handler raised\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'warn #f #f
                                                           #:msg "pool exhausted")
                                                      (log 'status #f #f
                                                           #:msg "listening on 8080")
                                                      (log 'error/continue #f #f
                                                           #:msg "handler raised")))
                             #:name
                             "The three events artanis raises itself map to warning, info and error"))

         (test "An unknown event logs at info with its label"
               (assert-equal #:expect "[INFO] [artanis] shutdown event [event=shutdown]\n"
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'shutdown #f #f)))
                             #:name
                             "A label added by a newer artanis logs instead of breaking a running server"))

         (test "Context bound around the adapter's call reaches the line"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html] [request-id=req-1234]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (with-log-context '((request-id
                                                                           . "req-1234"))
                                                        (log 'client 200
                                                             'text/html
                                                             #:request (request 'GET
                                                                                "/hello")))))
                             #:name
                             "Context bound when the adapter logs is on the line, which is the mechanics a middleware or a wrapper relies on"))

         (test "Redaction applies to the access line"
               (assert-false
                (string-contains
                 (parameterize ((default-redacted-keys '("token")))
                   (line-written-by 'info
                                    (lambda (log)
                                      (with-log-context '((token . "s3cr3t"))
                                        (log 'client 200 'text/html
                                             #:request (request 'GET "/hello"))))))
                 "s3cr3t")
                #:name
                "The adapter logs through the engine, so a context key masked with default-redacted-keys never reaches the line"))

         (test "Metadata the request already describes is not duplicated"
               (assert-equal #:expect
                             (string-append "[WARNING] [artanis] GET /hello -> 404 text/html"
                                            " [method=GET] [path=/hello] [status=404]"
                                            " [mime=text/html] [client=10.0.0.1]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'client 404
                                                           'text/html
                                                           #:request (request 'GET
                                                                              "/hello")
                                                           #:meta '((path
                                                                     . "/elsewhere")
                                                                    (client
                                                                     . "10.0.0.1")))))
                             #:name
                             "A metadata key the event already describes keeps the request's value, so a JSON line has one path"))

         (test "Metadata with a string key is not duplicated"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'client 200 'text/html
                                                           #:request (request 'GET "/hello")
                                                           #:meta '(("path" . "/elsewhere")))))
                             #:name
                             "A string key and its symbol spelling render to one name, so the request keeps its path"))

         (test "An application context with a string key cannot shadow a request field"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html] [request-id=req-1]\n")
                             #:got (line-written-with
                                    (list #:context
                                          (lambda (request)
                                            '(("path" . "/elsewhere")
                                              ("request-id" . "req-1"))))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request (request 'GET "/hello"))))
                             #:name
                             "The request's own field wins whichever spelling the context used"))

         (test "A string-keyed metadata field stays one JSON member"
               (assert-equal #:expect 1
                             #:got (occurrences
                                    "\"path\":"
                                    (raw-json-written-by
                                     'info
                                     (lambda (log)
                                       (log 'client 200 'text/html
                                            #:request (request 'GET "/hello")
                                            #:meta '(("path" . "/elsewhere"))))))
                             #:name
                             "The metadata's string key cannot become a second JSON path member"))

         (test "A number and its string spelling are one field"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html] [1=a]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'client 200 'text/html
                                                           #:request (request 'GET "/hello")
                                                           #:meta '((1 . "a") ("1" . "b")))))
                             #:name
                             "Both keys display as 1, so the first keeps the field on the line")
               (assert-equal #:expect 1
                             #:got (occurrences
                                    "\"1\":"
                                    (raw-json-written-by
                                     'info
                                     (lambda (log)
                                       (log 'client 200 'text/html
                                            #:request (request 'GET "/hello")
                                            #:meta '((1 . "a") ("1" . "b"))))))
                             #:name
                             "The JSON object has one member for the rendered name"))

         (test "A symbol and a string JSON would spell alike are one field"
               (assert-equal #:expect 1
                             #:got (occurrences
                                    "\"a b\":"
                                    (raw-json-written-by
                                     'info
                                     (lambda (log)
                                       (log 'client 200 'text/html
                                            #:request (request 'GET "/hello")
                                            #:meta (list (cons (string->symbol "a b")
                                                               "first")
                                                         (cons "a b" "second"))))))
                             #:name
                             "A symbol whose characters display escapes still names the same JSON member"))

         (test "The client address comes from the request's socket"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [client=127.0.0.1] [method=GET] [path=/hello]"
                                            " [status=200] [mime=text/html]\n")
                             #:got (call-with-client-request
                                    (lambda (client-request)
                                      (line-written-by 'info
                                                       (lambda (log)
                                                         (log 'client 200
                                                              'text/html
                                                              #:request client-request)))))
                             #:name
                             "A served request names its peer, the field artanis' default logger printed as [Remote]"))

         (test "A server event logs by its status"
               (assert-equal #:expect
                             "[ERROR] [artanis] server -> 503 text/html [status=503] [mime=text/html]\n"
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'server 503
                                                           'text/html)))
                             #:name
                             "The server event the framework documents is an error line when its status is one"))

         (test "An artanis message keeps one event on one line"
               (assert-equal #:expect
                             "[WARNING] [artanis] the pool is full\n"
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'warn #f #f
                                                           #:msg "the pool is full\n")))
                             #:name
                             "The `~%' the framework ends its messages with is dropped, so the console gets no blank line"))

         (test "A multi-line message is one line"
               (assert-equal #:expect
                             "[WARNING] [artanis] nginx is on, configure it first\n"
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (log 'warn #f #f
                                                           #:msg "nginx is on,\nconfigure it first\n")))
                             #:name
                             "The framework has a message that spans two lines, and a log line stays a line"))

         (test "One syslog record per event"
               (assert-equal #:expect 1
                             #:got (newline-count
                                    (syslog-written-by
                                     (lambda (log)
                                       (log 'warn #f #f
                                            #:msg "the pool is full\n"))))
                             #:name
                             "A trailing newline from the framework would be a second RFC 5424 record"))

         (test "The adapter follows Scriba's current-logger seam"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]\n"
                                            "[ERROR] [artanis] GET /loud -> 500 text/html"
                                            " [method=GET] [path=/loud] [status=500]"
                                            " [mime=text/html]\n")
                             #:got (let ((port (open-output-string)))
                                     (dynamic-wind
                                       (lambda () #t)
                                       (lambda ()
                                         (set-current-logger! (console-into port 'info))
                                         (let ((log (make-artanis-logger)))
                                           (log 'client 200 'text/html
                                                #:request (request 'GET "/hello"))
                                           (set-current-logger! (console-into port 'warning))
                                           (log 'client 200 'text/html
                                                #:request (request 'GET "/quiet"))
                                           (log 'client 500 'text/html
                                                #:request (request 'GET "/loud"))))
                                       (lambda () (set-current-logger! #f)))
                                     (get-output-string port))
                             #:name
                             "An adapter built without #:logger logs through the seam, and a swap changes what it emits"))

         (test "Building an adapter does not build the fallback"
               (assert-equal #:expect #t
                             #:got (with-environment
                                    "SCRIBA_LOGGER" "file"
                                    (lambda ()
                                      (with-environment
                                       "SCRIBA_FILE_PATH" "/nonexistent-dir/scriba.log"
                                       (lambda ()
                                         (let ((port (open-output-string))
                                               (saved (current-logger)))
                                           (dynamic-wind
                                               (lambda () #t)
                                               (lambda ()
                                                 (set-current-logger!
                                                  (console-into port 'info))
                                                 (let ((log (make-artanis-logger)))
                                                   (log 'client 200 'text/html
                                                        #:request (request 'GET "/hello"))))
                                               (lambda () (set-current-logger! saved)))
                                           (and (string-contains
                                                 (get-output-string port)
                                                 "GET /hello")
                                                #t))))))
                             #:name
                             "A broken auto-logger configuration is only a problem for the event that has no other logger"))

         (test "A client procedure names the real client behind a proxy"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [client=203.0.113.7] [method=GET] [path=/hello]"
                                            " [status=200] [mime=text/html]\n")
                             #:got (line-written-with
                                    (list #:client (lambda (request)
                                                     "203.0.113.7"))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request (request 'GET "/hello"))))
                             #:name
                             "A deployment behind nginx logs the client its proxy names, not the proxy's own socket"))

         (test "A client procedure is not consulted without a request"
               (assert-equal #:expect
                             (string-append "[WARNING] [artanis] the pool is full\n"
                                            "[INFO] [artanis] listening on 8080\n"
                                            "[WARNING] [artanis] Client closed [path=/ws]\n")
                             #:got (line-written-with
                                    (list #:client
                                          (lambda (request)
                                            (assq-ref (request-headers request)
                                                      'x-real-ip)))
                                    'info
                                    (lambda (log)
                                      (log 'warn #f #f #:msg "the pool is full")
                                      (log 'status #f #f #:msg "listening on 8080")
                                      (log 'websocket #f #f
                                           #:msg "Client closed"
                                           #:meta '((path . "/ws")))))
                             #:name
                             "A rate-limiter warning or a websocket failure logs through a client procedure, instead of raising wrong-type-argument on #f"))

         (test "A client procedure that declines falls back to the socket's peer"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [client=127.0.0.1] [method=GET] [path=/hello]"
                                            " [status=200] [mime=text/html]\n")
                             #:got (call-with-client-request
                                    (lambda (client-request)
                                      (let ((port (open-output-string)))
                                        ((make-artanis-logger
                                          #:logger (console-into port 'info)
                                          #:client (lambda (request) #f))
                                         'client 200 'text/html
                                         #:request client-request)
                                        (get-output-string port))))
                             #:name
                             "A header a proxy did not send leaves the socket's peer in the line, not a missing field"))

         (test "An application context adds fields to an event"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html] [request-id=req-1234]\n")
                             #:got (line-written-with
                                    (list #:context
                                          (lambda (request)
                                            '((request-id . "req-1234"))))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request (request 'GET "/hello"))))
                             #:name
                             "A proxied request id reaches every event that carries a request, after the request's own fields"))

         (test "An application context cannot shadow a request field"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html] [request-id=req-1]\n")
                             #:got (line-written-with
                                    (list #:context
                                          (lambda (request)
                                            '((path . "/elsewhere")
                                              (request-id . "req-1"))))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request (request 'GET "/hello"))))
                             #:name
                             "The request owns path, so a context cannot rename the route a line was written for"))

         (test "An application context is not consulted without a request"
               (assert-false
                (let ((called? #f))
                  (line-written-with
                   (list #:context
                         (lambda (request)
                           (set! called? #t)
                           '()))
                   'info
                   (lambda (log)
                     (log 'warn #f #f #:msg "the pool is full")))
                  called?)
                #:name
                "A rate-limiter warning has no request to hand a context procedure, so it is never called"))

         (test "A context without a field adds nothing"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]\n")
                             #:got (line-written-with
                                    (list #:context (lambda (request) #f))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request (request 'GET "/hello"))))
                             #:name
                             "A request without the header logs like one without the option"))

         (test "A context bound with both spellings keeps one field"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html] [tenant=a]\n")
                             #:got (line-written-by 'info
                                                    (lambda (log)
                                                      (with-log-context
                                                          '(("tenant" . "a")
                                                            (tenant . "b"))
                                                        (log 'client 200 'text/html
                                                             #:request (request 'GET "/hello")))))
                             #:name
                             "A duplicate the application bound reaches neither the line nor a JSON member"))

         (test "The adapter adopts a request's traceparent"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]"
                                            " [trace-id=4bf92f3577b34da6a3ce929d0e0e4736]"
                                            " [parent-id=00f067aa0ba902b7]\n")
                             #:got (line-written-with
                                    (list #:trace #t)
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request
                                           (request 'GET "/hello"
                                                    #:headers
                                                    '((traceparent
                                                       . "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"))))))
                             #:name
                             "An access line names the trace and the caller's span when the request carries them"))

         (test "A malformed traceparent adds no trace fields"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]\n")
                             #:got (line-written-with
                                    (list #:trace #t)
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request
                                           (request 'GET "/hello"
                                                    #:headers
                                                    '((traceparent . "junk"))))))
                             #:name
                             "A header no service can parse is ignored, not rendered as a trace"))

         (test "A trace and an application context join one line"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]"
                                            " [trace-id=4bf92f3577b34da6a3ce929d0e0e4736]"
                                            " [parent-id=00f067aa0ba902b7]"
                                            " [request-id=req-1]\n")
                             #:got (line-written-with
                                    (list #:trace #t
                                          #:context
                                          (lambda (request)
                                            '((request-id . "req-1")
                                              (trace-id . "not-the-trace"))))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request
                                           (request 'GET "/hello"
                                                    #:headers
                                                    '((traceparent
                                                       . "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"))))))
                             #:name
                             "The trace fields come first and the application's cannot overwrite them"))

         (test "An event inside a trace binding names one span"
               (assert-equal #:expect '(1 1 1)
                             #:got (trace-key-counts
                                    (line-written-with
                                     (list #:trace #t)
                                     'info
                                     (lambda (log)
                                       (with-traceparent traceparent-header
                                         (log 'client 200 'text/html
                                              #:request
                                              (request 'GET "/hello"
                                                       #:headers
                                                       `((traceparent
                                                          . ,traceparent-header))))))))
                             #:name
                             "The adapter's fields replace the binding's trace keys instead of appending a second set"))

         (test "A false field is not a field"
               (assert-equal #:expect
                             (string-append "[INFO] [artanis] GET /hello -> 200 text/html"
                                            " [method=GET] [path=/hello] [status=200]"
                                            " [mime=text/html]\n")
                             #:got (line-written-with
                                    (list #:context
                                          (lambda (request)
                                            '((request-id . #f))))
                                    'info
                                    (lambda (log)
                                      (log 'client 200 'text/html
                                           #:request (request 'GET "/hello"))))
                             #:name
                             "A context with no value for a field leaves the key off the line"))

         (test "Artanis' port argument is ignored"
               (assert-equal #:expect ""
                             #:got (let* ((port (open-output-string))
                                          (elsewhere (open-output-string)))
                                     ((make-artanis-logger
                                       #:logger (console-into port 'info))
                                      'client 200 'text/html
                                      #:request (request 'GET "/hello")
                                      #:port elsewhere)
                                     (get-output-string elsewhere))
                             #:name
                             "A Scriba logger owns its destination, so the adapter writes to it and not to the port artanis passes"))

         (test "The JSON backend receives the request as fields"
               (assert-equal #:expect 200
                             #:got (assoc-ref
                                    (json-written-by
                                     'info
                                     (lambda (log)
                                       (log 'client 200 'text/html
                                            #:request (request 'GET "/hello?a=1"))))
                                    "status")
                             #:name
                             "The status is a JSON number, ready to be grouped by an indexer"))))

(define (spec)
  ;; Outside the fiber scheduler too, so setenv does not run beside its threads.
  (veritas-run #:concurrent? #f artanis-suite))
