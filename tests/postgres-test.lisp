(in-package #:sql-query-postgres/tests)

(deftest ddl-postgres-backend
  (let* ((d (make-postgres-dialect))
         (ct (create-table :users
                (column :id :type :integer :primary-key t :autoincrement t)
                (column :email :type '(:varchar 255) :unique t)))
         (sql (nth-value 0 (compile-sql ct :dialect d))))
    (ok (search "SERIAL PRIMARY KEY" sql))
    (ok (search "VARCHAR(255)" sql))))

(deftest postgres-params-dollar
  (let* ((d (make-postgres-dialect))
         (stmt (select (columns :id) (from :t)
                       (where (:= :id (bindparam :id 42)))))
         (sql (nth-value 0 (compile-sql stmt :dialect d)))
         (params (nth-value 1 (compile-sql stmt :dialect d))))
    (ok (search "$1" sql))
    (ng (search "?" sql))
    (ok (equal '(42) params)))
  (let* ((d (make-postgres-dialect))
         (sql (nth-value 0 (compile-sql
                            (select (columns :id) (from :t) (where (:= :id 42)))
                            :dialect d))))
    (ok (search "= 42" sql) "bare literal inlined")
    (ng (search "$" sql))))

(deftest procedure-postgres
  (let* ((d (make-postgres-dialect))
         (stmt (create-procedure :bump
                  (params (in :by :integer))
                  (body (sql-fragment "UPDATE counters SET n = n + ?" 1))))
         (sql (nth-value 0 (compile-sql stmt :dialect d))))
    (ok (search "CREATE PROCEDURE" sql))
    (ok (search "LANGUAGE plpgsql" sql))
    (ok (equal '(1) (nth-value 1 (compile-sql stmt :dialect d))))
    (ok (search "CALL"
                (nth-value 0 (compile-sql (sql-call :bump 1) :dialect d))))))

(deftest dialect-registry
  (ok (typep (gethash :postgres sql-query:*sql-dialect-registry*)
             'postgres-dialect)))

(deftest postgres-seeded-jsonb-and-ops
  (let ((d (make-postgres-dialect)))
    (ok (string= "JSONB" (dialect-type-sql d :jsonb)))
    (ok (string= "JSON" (dialect-type-sql d :json)))
    (ok (string= "INTEGER[]" (dialect-type-sql d '(:array :integer))))
    (multiple-value-bind (sql params)
        (compile-sql
         (select (columns (ensure-expr '(:->> :payload "name")))
                 (from :events)
                 (where (ensure-expr `(:@> :payload ,(typed "{\"ok\":true}" :jsonb)))))
         :dialect d)
      (%assert-contains sql "->>" "@>" "CAST(" "AS JSONB" "'name'" "'{\"ok\":true}'")
      (ok (null params)))))

(deftest postgres-types-datetime-json-array
  (let ((d (make-postgres-dialect)))
    (ok (string= "JSONB" (dialect-type-sql d :jsonb)))
    (ok (string= "TIMESTAMPTZ" (dialect-type-sql d :timestamptz)))
    (ok (string= "INTEGER[]" (dialect-type-sql d '(:array :integer))))
    (ok (string= "BYTEA" (dialect-type-sql d :bson)))
    (let ((sql (%sql (select (columns (typed 1700000000 :timestamptz)
                                      (typed '(1 2 3) :int-array)
                                      (typed "{\"a\":1}" :jsonb))
                             (from :t))
                     d)))
      (%assert-contains sql "to_timestamp" "ARRAY[" "CAST(" "AS JSONB"))))

(deftest postgres-ops-and-helpers
  (let* ((d (make-postgres-dialect))
         (sql (%sql (select
                     (columns (jsonb-text :payload "name")
                              (jsonb-ref :payload "meta")
                              (date-trunc "day" :created)
                              (now)
                              (sql-func :extract (sql-raw "hour") :created)
                              (sql-func :current-date)
                              (array-lit 1 2 3)
                              (array-agg :id))
                     (from :events)
                     (where (jsonb-contains
                             :payload (typed "{\"ok\":true}" :jsonb))))
                    d)))
    (%assert-contains sql
                      "->>" "->" "date_trunc" "now(" "EXTRACT(" "FROM"
                      "CURRENT_DATE" "ARRAY[" "array_agg" "@>" "AS JSONB")))

(deftest postgres-func-registry-rename
  (let ((d (make-postgres-dialect)))
    (ok (find-sql-func d :jsonb-set))
    (ok (string= "jsonb_set" (sql-func-sql-name (find-sql-func d :jsonb-set))))
    (%assert-contains (%sql (select (columns (sql-func :gen-random-uuid)) (from :t)) d)
                      "gen_random_uuid(")))

(deftest layer2-postgres-plpgsql
  (let* ((d (make-postgres-dialect))
         (stmt (create-procedure :bump
                  (params (in :by :integer) (inout :n :integer))
                  (body
                   (let ((tmp :integer 0))
                     (if (:= :n 0)
                         (setf :n :by)
                         (setf :n (:+ :n :by)))
                     (loop :while (:< :tmp 3)
                           :do (setf :tmp (:+ :tmp 1)))
                     (when (:> :n 1000) (return))))))
         (sql (nth-value 0 (compile-sql stmt :dialect d))))
    (%assert-contains sql
                      "LANGUAGE plpgsql" "AS $$" "DECLARE" ":="
                      "IF " "THEN" "ELSE" "END IF"
                      "WHILE " "LOOP " "END LOOP" "EXIT"
                      "INTEGER := 0")
    (%assert-absent sql "END WHILE" "LEAVE")
    (ng (search "$1" sql) "no bind placeholders ($$ is plpgsql quoting)")
    (ok (null (nth-value 1 (compile-sql stmt :dialect d))))))

(deftest create-type-enum-postgres
  (let* ((d (make-postgres-dialect))
         (sql (nth-value 0 (compile-sql
                            (create-type :mood :enum '("sad" "ok" "happy"))
                            :dialect d)))
         (alter (nth-value 0 (compile-sql
                              (alter-type :mood (add-enum-value "meh" :after "ok"))
                              :dialect d))))
    (ok (search "CREATE TYPE" sql))
    (ok (search "AS ENUM" sql))
    (ok (search "'sad'" sql))
    (ok (search "'happy'" sql))
    (ok (search "ALTER TYPE" alter))
    (ok (search "ADD VALUE" alter))
    (ok (search "'meh'" alter))
    (ok (search "AFTER" alter))))

(deftest create-type-distinct-postgres
  (let ((sql (nth-value 0 (compile-sql (create-type :euros :as :numeric)
                                       :dialect (make-postgres-dialect)))))
    (ok (search "CREATE TYPE" sql))
    (ok (search "AS NUMERIC" sql))))

;;; ---- Vendor SQL gaps ----

(deftest postgres-on-conflict-do-nothing
  (let* ((d (make-postgres-dialect))
         (sql (%sql (insert-into :users (columns :email) (sql-values "a@b.c")
                                 (on-conflict :target '(:email) :action :nothing))
                    d)))
    (%assert-contains sql "INSERT INTO" "ON CONFLICT" "DO NOTHING")
    (ok (search "\"email\"" sql))))

(deftest postgres-on-conflict-do-update-returning
  (let* ((d (make-postgres-dialect))
         (sql (%sql (insert-into :users
                      (columns :email :name)
                      (sql-values "a@b.c" "ada")
                      (on-conflict :target '(:email)
                                   :action :update
                                   :set (list (:= :name "ada")))
                      (returning :id :email))
                    d)))
    (%assert-contains sql "ON CONFLICT" "DO UPDATE SET" "RETURNING")
    (ok (< (search "ON CONFLICT" sql) (search "RETURNING" sql)))))

(deftest postgres-on-conflict-constraint
  (let ((sql (%sql (insert-into :t (columns :a) (sql-values 1)
                                (on-conflict :constraint :t-a-key :action :nothing)))))
    (%assert-contains sql "ON CONFLICT ON CONSTRAINT" "DO NOTHING")))

(deftest postgres-copy-csv-stdin
  (let ((sql (%sql (copy-table :users :columns '(:id :name)
                               :direction :from :source :stdin
                               :format :csv
                               :options '(:header t :delimiter ",")))))
    (%assert-contains sql "COPY" "FROM STDIN" "WITH" "FORMAT CSV" "HEADER" "DELIMITER")))

(deftest postgres-copy-to-stdout
  (let ((sql (%sql (copy-table :users :direction :to :source :stdout :format :text))))
    (%assert-contains sql "COPY" "TO STDOUT" "FORMAT TEXT")))

(deftest postgres-materialized-view
  (let* ((d (make-postgres-dialect))
         (create (%sql (create-materialized-view :mv
                          (select (columns :id) (from :t))
                          :if-not-exists t)
                       d))
         (drop (%sql (drop-materialized-view :mv :if-exists t :cascade t) d))
         (refresh (%sql (refresh-materialized-view :mv :concurrently t) d)))
    (%assert-contains create "CREATE MATERIALIZED VIEW" "IF NOT EXISTS" "WITH DATA")
    (%assert-contains drop "DROP MATERIALIZED VIEW" "IF EXISTS" "CASCADE")
    (%assert-contains refresh "REFRESH MATERIALIZED VIEW" "CONCURRENTLY")))

(deftest postgres-partition-by-and-partition-of
  (let* ((d (make-postgres-dialect))
         (parent (%sql (create-table :meas
                          (column :logdate :type :date)
                          (column :peaktemp :type :integer)
                          (partition-by :range :logdate))
                       d))
         (child (%sql (create-table-partition-of :meas-y2024 :meas
                          :for-values '(:from ("2024-01-01") :to ("2025-01-01")))
                      d))
         (list-part (%sql (create-table-partition-of :meas-eu :meas
                              :for-values '(:in "EU" "UK"))
                          d))
         (hash-part (%sql (create-table-partition-of :meas-h0 :meas
                              :for-values '(:modulus 4 :remainder 0))
                          d)))
    (%assert-contains parent "PARTITION BY RANGE")
    (%assert-contains child "PARTITION OF" "FOR VALUES FROM" "TO")
    (%assert-contains list-part "FOR VALUES IN")
    (%assert-contains hash-part "MODULUS" "REMAINDER")))

(deftest postgres-create-trigger-execute-function
  (let ((sql (%sql (create-trigger :trg
                     :timing :after
                     :events '(:insert)
                     :table :users
                     :for-each :row
                     :function :users-audit))))
    (%assert-contains sql "CREATE TRIGGER" "AFTER INSERT" "FOR EACH ROW"
                      "EXECUTE FUNCTION")))

(deftest postgres-for-share-and-strengths
  (let ((d (make-postgres-dialect)))
    (%assert-contains (%sql (select (columns :id) (from :t) (for-share)) d)
                      "FOR SHARE")
    (%assert-contains (%sql (select (columns :id) (from :t)
                                    (for-update :strength :key-share :nowait t))
                            d)
                      "FOR KEY SHARE" "NOWAIT")
    (%assert-contains (%sql (select (columns :id) (from :t)
                                    (for-update :strength :no-key-update))
                            d)
                      "FOR NO KEY UPDATE")))

(deftest postgres-vendor-extension-registry
  (ok (find-sql-extension :on-conflict))
  (ok (find-sql-extension :copy-table))
  (ok (find-sql-extension :partition-by))
  (ok (typep (make-sql-extension :on-conflict :action :nothing) 'on-conflict-clause)))

(deftest postgres-json-encode-decode-through-json-protocol
  (let ((d (make-postgres-dialect)))
    (dolist (type '(:json :jsonb))
      (ok (string= "{\"a\":1,\"b\":[1,2]}"
                   (encode-sql-value d type '(("a" . 1) ("b" . #(1 2))))))
      (ok (string= "[1,2,3]" (encode-sql-value d type '(1 2 3))))
      (ok (string= "{\"ok\":true}" (encode-sql-value d type "{\"ok\":true}")))
      (let ((v (sql-type-read d type "{\"a\":[1,2]}")))
        (ok (hash-table-p v))
        (ok (equalp #(1 2) (gethash "a" v)))))))

(deftest postgres-alter-table-actions-one-statement
  (multiple-value-bind (sql params)
      (compile-sql (alter-table :t (add-column :a :type :integer) (drop-column :b))
                   :dialect (make-postgres-dialect))
    (ok (equal "ALTER TABLE \"t\" ADD COLUMN \"a\" INTEGER, DROP COLUMN \"b\"" sql))
    (ng (search ";" sql) "one statement")
    (ok (null params))))

(deftest postgres-delete-returning
  (let ((sql (%sql (delete-from :t (where (:= :id 1)) (returning :id)))))
    (ok (%has sql "DELETE FROM \"t\""))
    (ok (search " RETURNING \"id\"" sql))))

(deftest postgres-procedure-body-dollar-quote
  (flet ((proc-sql (text)
           (%sql (create-procedure :p
                                   (params (in :a :text))
                                   (body (let ((x :text text)) (setf :a :x)))))))
    (let ((plain (proc-sql "ab")))
      (ok (search "AS $$BEGIN" plain) "plain body keeps $$"))
    (dolist (text '("a$$b" "a$$ b $sq$ c $sq1$"))
      (let* ((sql (proc-sql text))
             (as (search " AS $" sql))
             (tag-end (position #\$ sql :start (+ as 5)))
             (tag (subseq sql (+ as 4) (1+ tag-end)))
             (body (subseq sql (1+ tag-end) (- (length sql) (length tag)))))
        (ok (> (length tag) 2) (format nil "tagged quote for ~s: ~a" text sql))
        (ok (string= tag (subseq sql (- (length sql) (length tag)))) "closes with the same tag")
        (ng (search tag body) "the tag does not occur in the body")
        (ok (search text body) "the literal is intact")))))

;;; Quoting vectors: SQLAlchemy 2.0 PostgreSQL dialect (sql-query tests/fixtures/quoting-vectors.py),
;;; standard_conforming_strings = on: identifiers double ", literals double '.
(defparameter *pg-quoting-vectors*
  '(("a\"b" "\"a\"\"b\"" "'a\"b'")
    ("a'b" "\"a'b\"" "'a''b'")
    ("a\\b" "\"a\\b\"" "E'a\\\\b'")
    ("a\\'b" "\"a\\'b\"" "E'a\\\\''b'")
    ("a--b" "\"a--b\"" "'a--b'")
    ("a/*b*/c" "\"a/*b*/c\"" "'a/*b*/c'")
    ("a;DROP TABLE t;--" "\"a;DROP TABLE t;--\"" "'a;DROP TABLE t;--'")
    ("a$$b" "\"a$$b\"" "'a$$b'")))

(deftest postgres-hostile-text-cannot-change-statement
  (loop for (text ident literal) in *pg-quoting-vectors*
        do (multiple-value-bind (sql params)
               (compile-sql (select (columns (col text) (lit text))
                                    (from text)
                                    (where (:= :a (bindparam :v text))))
                            :dialect (make-postgres-dialect))
             (ok (equal (format nil "SELECT ~a, ~a FROM ~a WHERE (\"a\" = $1)" ident literal ident)
                        sql)
                 (format nil "~s -> ~a" text sql))
             (ok (equal (list text) params) "bound value goes as a parameter")))
  (let ((nul (format nil "a~cb" (code-char 0))))
    (ok (signals (%sql (select (from nul))) 'sql-query-error) "NUL in an identifier")
    (ok (signals (%sql (select (columns (lit nul)))) 'sql-query-error) "NUL in a literal")
    (ok (equal (list nul) (%params (select (where (:= :a (bindparam :v nul))))))
        "a bound parameter may hold NUL")))

;;; String literals against psycopg (tests/vectors/gen-pg-literals.py), and
;;; read back the way the PostgreSQL lexer does with standard_conforming_strings
;;; on and off: same text, same end, whatever the setting.

(defun %pg-literal-vectors ()
  (with-open-file (in (asdf:system-relative-pathname
                       "sql-query-postgres" "tests/vectors/pg-literals.sexp")
                      :external-format :utf-8)
    (let ((*read-eval* nil))
      (read in))))

(defun %pg-read-literal (sql start standard-conforming-strings)
  "Read the string constant at START of SQL as PostgreSQL's lexer does.
Returns the text and the position after the closing quote."
  (let* ((escape (char-equal (char sql start) #\E))
         (i (if escape (1+ start) start))
         (escape (or escape (not standard-conforming-strings))))
    (assert (char= (char sql i) #\'))
    (incf i)
    (let ((out (make-string-output-stream)))
      (loop
        (let ((c (char sql i)))
          (cond ((and (char= c #\') (< (1+ i) (length sql)) (char= (char sql (1+ i)) #\'))
                 (write-char #\' out) (incf i 2))
                ((char= c #\') (return (values (get-output-stream-string out) (1+ i))))
                ((and escape (char= c #\\))
                 (let ((n (char sql (1+ i))))
                   (write-char (case n (#\n #\Newline) (#\t #\Tab) (t n)) out)
                   (incf i 2)))
                (t (write-char c out) (incf i))))))))

(deftest postgres-string-literal-matches-psycopg
  (let ((rows (%pg-literal-vectors)))
    (ok (= 20 (length rows)))
    (loop for (text expected) in rows
          do (ok (equal (format nil "SELECT ~a" expected) (%sql (select (columns (lit text)))))
                 (format nil "~s" text)))))

(deftest postgres-string-literal-reads-same-under-both-settings
  (loop for (text) in (%pg-literal-vectors)
        for sql = (%sql (select (columns (lit text)) (where (:= :a 1))))
        do (dolist (scs '(t nil))
             (multiple-value-bind (read end) (ignore-errors (%pg-read-literal sql 7 scs))
               (ok (and (equal text read)
                        (string= " WHERE (\"a\" = 1)" sql :start2 (or end 0)))
                   (format nil "~s scs=~a: ~a" text scs sql))))))
