(defsystem "sql-query-postgres"
  :version "0.2.3"
  :description "sql-query dialect backend — PostgreSQL"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "sql-query" "0.4.0") (:version "json-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "extensions")
               (:file "dialect")
               (:file "vendor"))
  :in-order-to ((test-op (test-op "sql-query-postgres/tests"))))

(defsystem "sql-query-postgres/tests"
  :depends-on ("sql-query-postgres" "json-backend-jzon"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "postgres-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
