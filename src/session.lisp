(uiop:define-package #:reblocks/session
  (:use #:cl)
  (:import-from #:alexandria
                #:curry
                #:ensure-gethash)
  (:import-from #:log)
  (:import-from #:lack.util)
  (:import-from #:lack.middleware.session.store.memory
                #:memory-store-stash)
  (:import-from #:lack.session.state.cookie)
  (:import-from #:bordeaux-threads
                #:make-recursive-lock
                #:with-recursive-lock-held
                #:with-lock-held
                #:make-lock)
  (:import-from #:trivial-garbage
                #:make-weak-hash-table)
  (:import-from #:alexandria
                #:ensure-gethash)
  (:import-from #:lack.session.store
                #:remove-session)
  (:import-from #:str
                #:starts-with-p)

  (:export
   #:with-session
   #:delete-value
   #:persistent-value
   #:delete-persistent-value
   #:persistent-session-p
   #:renew-id
   #:call-with-persistent-session-lock
   #:get-value
   #:gen-id
   #:in-session-p
   #:init
   ;; this function is defined in session-reset.lisp
   ;; to not introduce circular dependencies
   #:reset
   #:reset-local
   #:expire
   #:get-number-of-sessions
   #:make-session-middleware
   #:get-number-of-anonymous-sessions
   #:init-session))
(in-package #:reblocks/session)


(defvar *session* nil
  "Stores current requests's session")

(defvar *env* nil
  "Stores current lack environment to configure session's behaviour.")


(defvar *session-locks* (make-weak-hash-table :test #'eql
                                              :weakness :key)
  "Per-session locks to avoid having unrelated threads
  waiting.")


(defvar *session-lock-table-lock* (make-lock "*session-lock-table-lock*"))


(defun in-session-p ()
  "Checks if session is active and data can be safely retrived or stored."
  (when *session*
    t))


;; previously webapp-session-value
(defun get-value (key &optional (default nil default-given-p))
  "Get a session value from the currently running webapp.
KEY is compared using EQUAL."

  (unless *session*
    (error "Session was not created for this request!"))
  ;; TODO: seems, previously keys were separated for different weblocks apps
  ;;       but I've simplified it for now
  (if default-given-p
      (ensure-gethash key *session* default)
      (gethash key *session*)))


(defun (setf get-value) (value key)
  "Set a session value for the currently running webapp.
KEY is compared using EQUAL."

  (setf (gethash key *session*)
        value))


(defvar *persistent-values* nil
  "Hash table of persistent values for the current request, or NIL without a persistent store.")

(defvar *persistent-values-changed-p* nil
  "True when the current request has changed its persistent session values.")

(defvar *memory-persistent-values-key* (make-symbol "PERSISTENT-VALUES")
  "Private key for storing persistent values in the local session when no backend is configured.")


(defgeneric call-with-persistent-session-lock (store id thunk)
  (:documentation "Call THUNK under the store's exclusive session lock. Hold it
through reads and writes, including across web processes. ID is NIL for a new
session. Commit on normal return and propagate storage failures."))


(defun persistent-session-p ()
  "Return true if the current request has a persistent session store."
  (not (null *persistent-values*)))


(defun persistent-values ()
  (or *persistent-values*
      (ensure-gethash *memory-persistent-values-key* *session*
                      (make-hash-table :test 'equal))))


(defun persistent-value (key &optional default)
  "Read serializable session data. KEY is a string. Without a configured store
the value lives in memory. Replace values with SETF to persist changes."
  (check-type key string)
  (gethash key (persistent-values) default))


(defun (setf persistent-value) (value key)
  (check-type key string)
  (setf *persistent-values-changed-p* t
        (gethash key (persistent-values)) value))


(defun delete-persistent-value (key)
  "Remove KEY from the persistent portion of the current session."
  (check-type key string)
  (when (remhash key (persistent-values))
    (setf *persistent-values-changed-p* t)))


(defun clear-persistent-values ()
  (when *persistent-values*
    (clrhash *persistent-values*)
    (setf *persistent-values-changed-p* t)))


(defun renew-id ()
  "Replace the session cookie identifier at the end of the current request."
  (when *env*
    (setf (getf (getf *env* :lack.session.options) :change-id) t))
  (values))


;; Previously delete-webapp-session-value
(defun delete-value (key)
  "Clear the session value for the currently running app.

   KEY is compared using EQUAL."
  (remhash key *session*))


(defun gen-id (&optional (prefix "dom"))
  "Generates an ID unique accross the session. The generated ID can be
used to create IDs for html elements, widgets, etc."
  (let ((new-widget-id (1+ (or (get-value 'last-unique-id) -1))))
    (setf (get-value 'last-unique-id)
          new-widget-id)
    (apply #'concatenate 'string (mapcar #'princ-to-string (list prefix new-widget-id)))))


(defgeneric init (app)
  (:documentation "A method for this generic function should be defined to initialize application for a new user session.

                   It should return a widget which become a root widget."))


(defgeneric init-session (app)
  (:documentation "A method for this generic function should be defined to initialize application for a new user session.

                   On the moment it get called session has-map already exists and you can use GET-VALUE function to set
                   some values.")
  (:method ((app t))))


(defun expire ()
  "Deletes current session id for the browser.

   On the next HTTP request a new session will be created."
  (unless (or *session* *env*)
    (error "Expire should be called inside with-session call."))

  (setf (getf (getf *env* :lack.session.options)
              :expire)
        t)
  (values))


(defvar *bad-dispach*)

(defvar *good-dispatch*)

(defun current-print-settings ()
  (setf *bad-dispach*
        *print-pprint-dispatch*)
  
  (with-output-to-string (stream)
    (loop for s being the external-symbol of (find-package :common-lisp)
          when (starts-with-p "*PRINT"
                              (symbol-name s))
            collect (list s
                          (if (boundp s)
                              (symbol-value s)
                              :unbound)) into results
          finally (loop for (s value) in (sort results
                                               #'string<
                                               :key #'first)
                        unless (string= s "*PRINT-PPRINT-DISPATCH*")
                          do (format stream "~S: ~S~%"
                                     s value)))))


(defun get-lock (&optional session)
  (let ((session (or session
                     *session*)))
    (unless session
      (error "There is no current session."))
    
    (with-lock-held (*session-lock-table-lock*)
      (ensure-gethash session
                      *session-locks*
                      (progn
                        ;; (log:error "Print settings:~%~"
                        ;;            (current-print-settings))
                        (make-recursive-lock
                         ;; "Session lock for session"
                         
                         (format nil "Session lock for session ~S"
                                 session)
                         ))))))

(declaim (inline call-with-session-lock))

(defun call-with-session-lock (session thunk)
  (with-recursive-lock-held ((get-lock session))
    (funcall thunk)))


(defmacro with-session-lock ((&optional session)
                             &body body)
  `(flet ((with-session-lock-thunk ()
            ,@body))
     (declare (dynamic-extent #'with-session-lock-thunk))
     (call-with-session-lock ,session
                             #'with-session-lock-thunk)))


(defun call-with-session (lack-env func)
  (let ((*session* (getf lack-env :lack.session))
        (*env* lack-env))
    (restart-case
        (with-session-lock (*session*)
          (funcall func))
      (reset-session ()
        :report "Reset current Reblocks session and return 500."
        (log:warn "Resetting current session.")
        (clrhash *session*)
        (list 500 nil (list "Please, reload page to start a new session."))))))


(defmacro with-session ((env) &body body)
  "Sets dynamic binding for *session* and *env*"
  `(call-with-session ,env
                      (lambda () ,@body)))


(defvar !get-number-of-sessions nil
  "This variable will contain a function after the session middleware will be created.")

(defvar !get-number-of-anonymous-sessions nil
  "This variable will contain a function after the session middleware will be created.")

(defvar !map-sessions nil
  "This variable will contain a function after the session middleware will be created.")

(defun get-number-of-sessions ()
  (unless !get-number-of-sessions
    (error "Please, call make-session-middleware first."))
  (funcall !get-number-of-sessions))


(defun get-number-of-anonymous-sessions ()
  "Returns a number of sessions where :user key is NIL."
  (unless !get-number-of-anonymous-sessions
    (error "Please, call make-session-middleware first."))
  (funcall !get-number-of-anonymous-sessions))


(defun map-sessions (thunk &rest keys)
  (unless !map-sessions
    (error "Please, call make-session-middleware first."))
  (apply !map-sessions thunk keys))


(defvar *allowed-samesite-policies*
  (list :lax :strict :none))


(defun allowed-samesite-policy-p (value)
  (member value *allowed-samesite-policies*))


(deftype samesite-policy-type ()
  `(and keyword
        (satisfies allowed-samesite-policy-p)))


(defun wrap-persistent-session (app memory-store persistent-store state)
  "Wrap APP with session middleware that uses two stores.

Use STATE to read the session ID from the cookie. Under the session
lock, load pages and actions from MEMORY-STORE and persistent values
from PERSISTENT-STORE. After a restart, restore the saved values and
start with an empty local session. If a saved session has expired or
was removed, discard its local state too.

Run APP and save any changes before releasing the lock. If APP changes
the session ID, move the session to the new ID. If APP expires the
session, remove it from both stores. Update the cookie when needed."
  (check-type app function)
  (check-type memory-store lack.middleware.session.store.memory:memory-store)
  (check-type state lack/middleware/session/state:state)

  (flet ((persistent-session-middleware (env)
           (let ((cookie-id (lack.session.state.cookie:extract-sid state env)))
             (flet ((persistent-session-thunk ()
                      (let* ((saved (and cookie-id (lack.session.store:fetch-session persistent-store cookie-id)))
                             (local (and cookie-id (lack.session.store:fetch-session memory-store cookie-id)))
                             ;; A local session previously backed by storage is invalid once
                             ;; its persistent record has been revoked or has expired.
                             (local (if (and local (gethash 'persistent-session local) (null saved))
                                      (progn (remove-session memory-store cookie-id) nil)
                                      local))
                             (existing-p (or saved local))
                             (id (if existing-p cookie-id
                                   (lack.session.state.cookie:generate-sid state env)))
                             (session (or local (make-hash-table :test 'equal)))
                             (*persistent-values* (or saved (make-hash-table :test 'equal)))
                             (*persistent-values-changed-p* nil)
                             (options (list :id id :new-session (not existing-p) :change-id nil :expire nil)))
                        (setf (getf env :lack.session) session
                              (getf env :lack.session.options) options)
                        (let* ((response (funcall app env))
                               (rotate-p (getf options :change-id))
                               (expire-p (getf options :expire))
                               (next-id (if rotate-p (lack.session.state.cookie:generate-sid state env) id)))
                          (when (or rotate-p expire-p)
                            (remove-session persistent-store id)
                            (remove-session memory-store id))
                          (unless expire-p
                            (when (or rotate-p *persistent-values-changed-p*)
                              (cond
                                ((plusp (hash-table-count *persistent-values*))
                                 (lack.session.store:store-session persistent-store next-id *persistent-values*)
                                 (setf saved t))
                                (saved
                                 (unless rotate-p
                                   (remove-session persistent-store id))
                                 (setf saved nil))))
                            (if saved
                              (setf (gethash 'persistent-session session) t)
                              (remhash 'persistent-session session))
                            (lack.session.store:store-session memory-store next-id session))
                          (if expire-p
                            (lack.session.state.cookie:expire-state state id response options)
                            (lack/middleware/session/state:finalize-state state next-id response options))))))
               (call-with-persistent-session-lock persistent-store
                                                  cookie-id
                                                  #'persistent-session-thunk)))))
    #'persistent-session-middleware))


(defun make-session-middleware (&key persistent-store secure-cookie (samesite-policy :lax) (public-session-keys
                                                             (list (cons "REBLOCKS/PAGE" "SESSION-PAGES"))))
  ;; We don't want to expose session store as a global variable,
  ;; that is why we use these closures to extract statistics.
  (check-type samesite-policy samesite-policy-type
              (format nil "one of ~{~S~#[~; or ~:;, ~]~}"
                      *allowed-samesite-policies*))
  
  (let* ((store (lack.session.store.memory:make-memory-store))
         (state (lack.session.state.cookie:make-cookie-state :samesite samesite-policy
                                                             ;; This is requirement
                                                             ;; to mark cookie as Secure
                                                             ;; when SameSite is None.
                                                             :httponly (not (null persistent-store))
                                                             :secure (or secure-cookie
                                                                         (eql samesite-policy :none)))))
    (flet ((get-number-of-sessions ()
             (let ((hash (memory-store-stash store)))
               (hash-table-count hash)))
           (get-number-of-anonymous-sessions ()
             (let ((hash (memory-store-stash store)))
               (loop for session-hash being the hash-values in hash
                     unless (gethash :user session-hash)
                     summing 1)))
           (map-sessions (thunk &rest keys)
             ;; For security reasons, we allow to access only
             ;; a few keys inside the session
             (loop for key in keys
                   unless (member key public-session-keys
                                  :key (lambda (pk)
                                         (intern (cdr pk)
                                                 (car pk))))
                   do (error "Unable to access ~A key in the session object."
                             key))
             
             (loop with hash = (memory-store-stash store)
                   with expired-session-ids = nil
                   for session-hash being the hash-values in hash using (hash-key session-id)
                   do (with-session-lock (session-hash)
                        (restart-case
                            (let* ((arguments
                                     (loop for key in keys
                                           collect (gethash key session-hash)))
                                   (results (apply thunk arguments)))
                              (loop for key in keys
                                    for result in results
                                    do (setf (gethash key session-hash)
                                             result)))
                          (expire-session ()
                            :report "Remove current session from the session store."
                            (push session-id expired-session-ids))))
                   finally (mapc (curry #'remove-session store)
                                 expired-session-ids)))
           (session-middleware (app)
             (if persistent-store
               (wrap-persistent-session app store persistent-store state)
               (funcall (lack.util:find-middleware :session) app
                        :store store
                        :state state))))
      (setf !get-number-of-sessions
            #'get-number-of-sessions)
    
      (setf !get-number-of-anonymous-sessions
            #'get-number-of-anonymous-sessions)
      
      (setf !map-sessions
            #'map-sessions)
    
      #'session-middleware)))
