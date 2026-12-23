(uiop:define-package #:reblocks/session/postgres
  (:use #:cl)
  (:import-from #:lack.session.store)
  (:import-from #:reblocks/session
                #:call-with-persistent-session-lock)
  (:import-from #:dbi)
  (:import-from #:yason)
  (:export #:make-postgres-store
           #:delete-expired-sessions))
(in-package #:reblocks/session/postgres)


(defclass postgres-store ()
  ((connector :initarg :connector :reader connector)
   (disconnector :initarg :disconnector :reader disconnector)
   (lifetime :initarg :lifetime :reader lifetime)
   (table-name :initarg :table-name :reader table-name)))

(defvar *connection* nil
  "DBI connection bound for the current request's persistent session transaction.")

(defun session-table-name (schema)
  (check-type schema (or null string))
  (if schema
      (progn
        (when (or (zerop (length schema)) (find (code-char 0) schema))
          (error "Invalid PostgreSQL schema name: ~S" schema))
        (with-output-to-string (stream)
          (write-char #\" stream)
          (loop for character across schema
                do (when (char= character #\")
                     (write-char #\" stream))
                   (write-char character stream))
          (write-string "\".reblocks_session" stream)))
      "reblocks_session"))

(defun make-postgres-store (connector &key (disconnector #'dbi:disconnect)
                                           (lifetime 86400) schema)
  "Create a session store using a dedicated DBI connection per request.
Create REBLOCKS_SESSION with ID (text primary key), SESSION_DATA (text) and
EXPIRES_AT (timestamptz). Values must round-trip through YASON as JSON.

SCHEMA is an optional PostgreSQL schema name. If NIL, use the connection's
search path."
  (check-type lifetime (integer 1))
  (make-instance 'postgres-store :connector connector :disconnector disconnector
                                 :lifetime lifetime
                                 :table-name (session-table-name schema)))

(defmethod call-with-persistent-session-lock ((store postgres-store) id thunk)
  (let ((*connection* (funcall (connector store))))
    (unwind-protect
         (dbi:with-transaction *connection*
           (when id
             (dbi:do-sql *connection*
                         "SELECT pg_advisory_xact_lock(hashtext('reblocks_session'), hashtext(?))"
                         (list id)))
           (funcall thunk))
      (funcall (disconnector store) *connection*))))

(defmethod lack.session.store:fetch-session ((store postgres-store) id)
  (let* ((query (dbi:prepare *connection*
                            (format nil "SELECT session_data FROM ~A
                                          WHERE id = ? AND expires_at > clock_timestamp() FOR UPDATE"
                                    (table-name store))))
         (data (getf (dbi:fetch (dbi:execute query (list id))) :|session_data|)))
    (when data
      (yason:parse data))))

(defmethod lack.session.store:store-session ((store postgres-store) id session)
  (let ((data (with-output-to-string (stream)
                (yason:encode session stream))))
    (dbi:do-sql *connection*
                (format nil "INSERT INTO ~A (id, session_data, expires_at)
                             VALUES (?, ?, clock_timestamp() + (?::integer * interval '1 second'))
                             ON CONFLICT (id) DO UPDATE SET session_data = EXCLUDED.session_data"
                        (table-name store))
                (list id data (lifetime store)))))

(defmethod lack.session.store:remove-session ((store postgres-store) id)
  (dbi:do-sql *connection*
              (format nil "DELETE FROM ~A WHERE id = ?" (table-name store))
              (list id)))

(defun delete-expired-sessions (connection &key schema)
  "Remove expired sessions using CONNECTION and its current transaction.
Pass the same SCHEMA as to MAKE-POSTGRES-STORE. If NIL, use the connection's
search path."
  (dbi:do-sql connection
              (format nil "DELETE FROM ~A WHERE expires_at <= clock_timestamp()"
                      (session-table-name schema))))
