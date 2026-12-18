(in-package #:a2a-backend-httpjson/tests)

(defun %agent ()
  (a2a-protocol:make-a2a-agent :name "echo"))

(defun %send-body (&optional (text "hi"))
  (a2a-protocol:encode-json
   (a2a-protocol:json-object
    "message" (a2a-protocol:encode-message
               (a2a-protocol:make-a2a-message :text text)))))

(defun %headers ()
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "a2a-version" h) "1.0")
    h))

(deftest backend-class
  (ok (typep (a2a-backend-httpjson:make-httpjson-a2a-backend)
             'a2a-backend-httpjson:httpjson-a2a-backend)))

(deftest well-known-card
  (let* ((app (a2a-backend-httpjson:make-a2a-app (%agent)))
         (res (funcall app (list :request-method :get
                                 :path-info "/.well-known/agent-card.json"))))
    (ok (eql 200 (first res)))
    (let ((card (a2a-protocol:decode-json (first (third res)))))
      (ok (equal "echo" (gethash "name" card)))
      (ok (null (gethash "protocolVersion" card)))
      (ok (plusp (length (gethash "supportedInterfaces" card)))))))

(deftest rest-send-and-get
  (let* ((agent (%agent))
         (app (a2a-backend-httpjson:make-a2a-app agent))
         (sent (funcall app (list :request-method :post
                                  :path-info "/message:send"
                                  :raw-body (%send-body "pong")
                                  :headers (%headers)))))
    (ok (eql 200 (first sent)))
    (let* ((body (a2a-protocol:decode-json (first (third sent))))
           (task (a2a-protocol:decode-send-result body)))
      (ok (eq :completed (a2a-protocol:a2a-task-state task)))
      (let* ((id (a2a-protocol:a2a-task-id task))
             (got (funcall app (list :request-method :get
                                     :path-info (format nil "/tasks/~a" id)
                                     :headers (%headers))))
             (got-task (a2a-protocol:decode-task
                        (a2a-protocol:decode-json (first (third got))))))
        (ok (eql 200 (first got)))
        (ok (equal id (a2a-protocol:a2a-task-id got-task)))))))

(deftest rest-list-and-cancel
  (let* ((agent (%agent))
         (app (a2a-backend-httpjson:make-a2a-app agent)))
    (funcall app (list :request-method :post
                       :path-info "/message:send"
                       :raw-body (%send-body "a")
                       :headers (%headers)))
    (let* ((listed (funcall app (list :request-method :get
                                      :path-info "/tasks"
                                      :query-string "pageSize=10"
                                      :headers (%headers))))
           (body (a2a-protocol:decode-json (first (third listed)))))
      (ok (eql 200 (first listed)))
      (ok (eql 1 (gethash "totalSize" body)))
      (ok (equal "" (gethash "nextPageToken" body))))))

(deftest rest-stream
  (let* ((app (a2a-backend-httpjson:make-a2a-app (%agent)))
         (res (funcall app (list :request-method :post
                                 :path-info "/message:stream"
                                 :raw-body (%send-body "stream")
                                 :headers (%headers)))))
    (ok (eql 200 (first res)))
    (ok (search "text/event-stream" (getf (second res) :content-type)))
    (let ((events (with-input-from-string (s (first (third res)))
                    (sse-protocol:collect-sse-events s))))
      (ok (= 3 (length events))))))

(deftest rest-unknown-task-404
  (let* ((app (a2a-backend-httpjson:make-a2a-app (%agent)))
         (res (funcall app (list :request-method :get
                                 :path-info "/tasks/missing"
                                 :headers (%headers))))
         (body (a2a-protocol:decode-json (first (third res)))))
    (ok (eql 404 (first res)))
    (ok (eql a2a-protocol:+a2a-error-task-not-found+
             (gethash "code" (gethash "error" body))))))

(deftest missing-http-backend-signals
  (let ((http-protocol:*http-backend* nil))
    (ok (signals (a2a-protocol:send-message
                  (a2a-backend-httpjson:make-httpjson-a2a-backend
                   :url "http://127.0.0.1:9/")
                  (a2a-protocol:make-a2a-message :text "x"))
                 'a2a-protocol:a2a-error))))

(deftest resubscribe-is-unsupported
  (ok (signals (a2a-protocol:resubscribe-task
                (a2a-backend-httpjson:make-httpjson-a2a-backend
                 :url "http://127.0.0.1:9/")
                "t1")
               'a2a-protocol:a2a-unsupported)))

(deftest transport-is-http-rpc
  (ok (typep (a2a-backend-httpjson:make-httpjson-rpc-transport
              :url "http://127.0.0.1/")
             'rpc-backend-http:http-rpc-transport)))

(defun %free-port ()
  (let* ((sock (usocket:socket-listen "127.0.0.1" 0 :reuseaddress t))
         (port (usocket:get-local-port sock)))
    (usocket:socket-close sock)
    port))

(defun %bind-async-libuv ()
  (handler-case
      (progn
        (asdf:load-system "event-backend-libuv")
        (let* ((maker (find-symbol "MAKE-LIBUV-BACKEND" :event-backend-libuv))
               (eb (funcall maker))
               (el (event-protocol:make-event-loop eb)))
          (setf http-backend-async:*event-backend-maker* (lambda () eb)
                event-protocol:*event-backend* eb
                event-protocol:*event-loop* el
                http-protocol:*http-backend* (http-backend-async:make-async-backend))
          t))
    (error () nil)))

(defmacro with-live-http (&body body)
  `(progn
     (http-server-backend-hunchentoot:use-hunchentoot-backend)
     (if (%bind-async-libuv)
         (event-protocol:with-event-backend (event-protocol:*event-backend*)
           (event-protocol:with-event-loop-var (event-protocol:*event-loop*)
             ,@body))
         (let ((http-protocol:*http-backend*
                 (http-backend-dexador:make-dexador-backend)))
           ,@body))))

(deftest live-http-stream-message
  (with-live-http
    (let ((port (%free-port)))
      (http-server-protocol:with-server
          (s (a2a-backend-httpjson:make-a2a-app (%agent))
             :host "127.0.0.1" :port port)
        (sleep 0.2)
        (let* ((backend (a2a-backend-httpjson:make-httpjson-a2a-backend
                         :url (format nil "http://127.0.0.1:~a" port)))
               (result (a2a-protocol:stream-message
                        backend (a2a-protocol:make-a2a-message :text "stream")))
               (events (a2a-protocol:a2a-stream-events result)))
          (ok (= 3 (length events)))
          (ok (gethash "task" (first events)))
          (ok (gethash "artifactUpdate" (second events)))
          (ok (gethash "statusUpdate" (third events))))))))

;;; #10: make-a2a-app / serve-a2a-httpjson :authenticate → dispatch-a2a-method :principal.

(defun %header-principal (env)
  "Test authenticator: the X-Test-Principal header, NIL without one."
  (gethash "x-test-principal" (getf env :headers)))

(defun %input-required-agent ()
  (let ((agent (a2a-protocol:make-a2a-agent
                :name "held"
                :extended-card (a2a-protocol:make-agent-card :name "private")
                :handler (lambda (agent message task &key)
                           (declare (ignore agent message))
                           (setf (a2a-protocol:a2a-task-state task) :input-required)
                           task))))
    (setf (a2a-protocol:agent-card-capabilities (a2a-protocol:a2a-agent-card agent))
          '(:streaming t :push-notifications nil :extended-agent-card t))
    agent))

(defun %client (url who)
  (a2a-backend-httpjson:make-httpjson-a2a-backend
   :url url :headers (and who (list (cons "X-Test-Principal" who)))))

(defun %not-found-p (thunk)
  (handler-case (progn (funcall thunk) nil)
    (a2a-protocol:a2a-error (c)
      (eql a2a-protocol:+a2a-error-task-not-found+ (a2a-protocol:a2a-error-code c)))))

(defun %task-ids (backend)
  (map 'list (lambda (task) (gethash "id" task))
       (gethash "tasks" (a2a-protocol:list-tasks backend))))

(defun %send (backend text)
  (a2a-protocol:a2a-task-id
   (a2a-protocol:send-message backend (a2a-protocol:make-a2a-message :text text))))

(deftest live-tasks-are-scoped-to-the-caller
  (http-server-backend-hunchentoot:use-hunchentoot-backend)
  (let* ((http-backend-async:*event-backend-maker*
           (lambda () (event-backend-libuv:make-libuv-backend)))
         (http-protocol:*http-backend* (http-backend-async:make-async-backend))
         (port (%free-port))
         (server (a2a-backend-httpjson:serve-a2a-httpjson (%input-required-agent)
                                                          :port port
                                                          :authenticate #'%header-principal)))
    (unwind-protect
         (progn
           (sleep 0.2)
           (let* ((url (format nil "http://127.0.0.1:~a" port))
                  (alice (%client url "alice"))
                  (bob (%client url "bob"))
                  (anon (%client url nil))
                  (a-id (%send alice "A"))
                  (b-id (%send bob "B"))
                  (n-id (%send anon "anonymous")))
             (ok (equal (list a-id) (%task-ids alice)))
             (ok (equal (list b-id) (%task-ids bob)))
             (ok (equal (list n-id) (%task-ids anon)) "no credentials: only anonymous tasks")
             (ok (%not-found-p (lambda () (a2a-protocol:get-task bob a-id))))
             (ok (%not-found-p (lambda () (a2a-protocol:cancel-task bob a-id))))
             (ok (%not-found-p (lambda () (a2a-protocol:get-task anon a-id))))
             (ok (%not-found-p (lambda () (a2a-protocol:get-task alice n-id))))
             (ok (equal a-id (a2a-protocol:a2a-task-id (a2a-protocol:get-task alice a-id))))
             (ok (a2a-protocol:cancel-task alice a-id))
             (testing "the extended card needs an authenticated caller"
               (flet ((card-status (who)
                        (http-protocol:response-status
                         (http:get (format nil "~a/extendedAgentCard" url)
                                   :headers (and who (list (cons "X-Test-Principal" who)))))))
                 (ok (= 200 (card-status "alice")))
                 (ok (/= 200 (card-status nil)))))))
      (http-server-protocol:stop server))))

(deftest without-authenticate-every-caller-is-anonymous
  (http-server-backend-hunchentoot:use-hunchentoot-backend)
  (let ((http-backend-async:*event-backend-maker*
          (lambda () (event-backend-libuv:make-libuv-backend)))
        (http-protocol:*http-backend* (http-backend-async:make-async-backend))
        (port (%free-port)))
    (http-server-protocol:with-server
        (s (a2a-backend-httpjson:make-a2a-app (%input-required-agent))
           :host "127.0.0.1" :port port)
      (sleep 0.2)
      (let* ((url (format nil "http://127.0.0.1:~a" port))
             (a-id (%send (%client url "alice") "A")))
        (ok (equal (list a-id) (%task-ids (%client url "bob")))
            "a header alone proves nothing: both are the anonymous caller")))))

(deftest rest-body-limits
  ;; #7: the body goes through http-server-protocol's reader.
  (let ((app (a2a-backend-httpjson:make-a2a-app (%agent))))
    (let ((http-server-protocol:*max-request-body-bytes* 16))
      (ok (eql 413 (first (funcall app (list :request-method :post
                                             :path-info "/message:send"
                                             :raw-body (%send-body "too long a body")
                                             :headers (%headers)))))
          "over the limit: 413"))
    (ok (eql 400 (first (funcall app (list :request-method :post
                                           :path-info "/message:send"
                                           :raw-body (coerce #(123 255 125)
                                                             '(vector (unsigned-byte 8)))
                                           :headers (%headers)))))
        "bad UTF-8: 400")))
