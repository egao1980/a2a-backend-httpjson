(defsystem "a2a-backend-httpjson"
  :version "0.3.0"
  :description "HTTP+JSON REST binding for a2a-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "a2a-protocol" "0.3.0") (:version "rpc-protocol" "0.3.0") "rpc-backend-http"
               "http-protocol" (:version "http-server-protocol" "0.8.0")
               "sse-protocol" "babel")
  :properties (:cl-repo (:ci (:with ("dissect"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "a2a-backend-httpjson/tests"))))

(defsystem "a2a-backend-httpjson/tests"
  :depends-on ("a2a-backend-httpjson"
               "http-server-backend-hunchentoot"
               "http-backend-async"
               "event-backend-libuv"
               "http-backend-dexador"
               "event-protocol"
               "usocket"
               (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
