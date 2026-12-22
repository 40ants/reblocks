(uiop:define-package #:reblocks/doc/session
  (:use #:cl)
  (:import-from #:40ants-doc
                #:defsection)
  (:import-from #:reblocks/doc/example
                #:defexample)
  (:import-from #:reblocks/session
                #:with-session
                #:get-value
                #:delete-value
                #:gen-id
                #:in-session-p
                #:init-session
                #:reset
                #:expire
                #:get-number-of-sessions
                #:make-session-middleware
                                         
                #:get-number-of-anonymous-sessions))
(in-package #:reblocks/doc/session)


(defsection @session (:title "Using the Session"
                      :ignore-words ("REBLOCKS"
                                     "SESSION"
                                     "HTML"
                                     "HTTP"
                                     "ID"))

  "
The functions and macros to manipulate sessions are defined in the
REBLOCKS/SESSION package.

# Session initialization

When a new user opens the site in a browser, Reblocks does these steps:

* Creates a new session object. You can consider it a hash table where some
  data can be stored.
* Generates a unique ID and puts this session object in the hash map of all
  sessions.
* Calls the INIT-SESSION generic function to determine which widget should be shown to the user.
* Renders the root widget to HTML and sends it to the browser.
* Along with this HTML response, sends the `Set-Cookie` header to save the session ID
  in the browser.

The method you define for the INIT-SESSION generic function should return a root widget.
This widget may include children and render them in its
REBLOCKS/WIDGET:RENDER generic function implementation.

You will find an example of [INIT-SESSION][generic function] in the REBLOCKS/DOC/QUICKSTART::@QUICKSTART section.

# Storing data

You can store any kind of data in a session.

To set a value, use `(SETF GET-VALUE)` function.

For example, you might want to store information about the current user if they logged in:

"
  (login-example reblocks-example)
  (@persistent-sessions section)

  "# API"
  ;; (with-session macro)
  ;; (get-value function)
  ;; (delete-value function)
  ;; (gen-id function)
  ;; (in-session-p function)
  ;; (init-session generic-function)
  ;; (reset function)
  ;; (expire function)
  ;; (get-number-of-sessions function)
  ;; (make-session-middleware function)
  ;; (get-number-of-anonymous-sessions function)
  )


(defsection @persistent-sessions (:title "Persistent sessions"
                                  :ignore-words ("ASDF" "DBI" "HTTPS" "ID" "JSON" "NIL" "SQL"))
  "
Pass `:persistent-session-store` to `reblocks/server:start` and set
`:secure-session-cookie t` for HTTPS. The browser sends the same session ID
for both persistent and process-local state. Use
`reblocks/session:persistent-value` with string keys for serializable
values and `reblocks/session:delete-persistent-value` to remove them.
Write changes with `setf`. Pages, widgets, actions and hooks use the
process-local session accessed by `reblocks/session:get-value`. After a
restart, the saved values are available and Reblocks creates new pages
and actions. If the browser sends an action from an old page, Reblocks
can redirect it to a fresh copy of the page.

The PostgreSQL backend is an optional ASDF subsystem,
`reblocks/session/postgres`. Load it explicitly before using the backend.

```lisp
(asdf:load-system :reblocks/session/postgres)
```

In an ASDF application, declare `reblocks/session/postgres` as a
dependency. The subsystem provides `make-postgres-store`. Supply a
function that opens a dedicated DBI connection. By default, the store looks up the table in the connection's
search path. To use a specific schema, pass its name as a string with
`:schema` and create the table in that schema. For example, use
`(reblocks/session/postgres:make-postgres-store #'open-connection :schema \"app_sessions\")` for
`app_sessions.reblocks_session`.

Use this table definition.

```sql
CREATE TABLE reblocks_session (
    id TEXT PRIMARY KEY,
    session_data TEXT NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    expires_at TIMESTAMPTZ NOT NULL
);
CREATE INDEX reblocks_session_expires_idx ON reblocks_session (expires_at);
```

This adapter accepts JSON values and defaults to an absolute lifetime of
86400 seconds. Schedule `delete-expired-sessions` with a DBI connection
to reclaim expired rows. Pass the same `:schema` option to the cleanup function.

Custom stores implement Lack's `fetch-session`, `store-session` and
`remove-session` and Reblocks' `call-with-persistent-session-lock`.
The lock must cover the entire request, including final storage changes,
and coordinate servers sharing the store. A fetch must return an
independent hash table with string keys or NIL for a missing or expired
session. Write session values during the synchronous request handler.
")


(defexample login-example ()
  (reblocks/widget:defwidget login-example ()
    ())

  (defmethod reblocks/widget:render ((widget login-example))
    (reblocks/html:with-html ()
      (flet ((login-callback (&key login &allow-other-keys)
               (setf (reblocks/session:get-value :user) login)
               (reblocks/widget:update widget))
             (reset-callback (&rest args)
               (declare (ignore args))
               (reblocks/session:reset)
               (reblocks/widget:update widget)))
        (let* ((login-code (reblocks/actions:make-js-form-action #'login-callback))
               (reset-code (reblocks/actions:make-js-form-action #'reset-callback))
               (user (reblocks/session:get-value :user)))

          (:h3 "Session management example")
          
          (:form :method "POST"
                 :onsubmit (if user
                               reset-code
                               login-code)
                 (:table
                  (:tr
                   (cond
                     (user
                      (:td (format nil "Hello ~A" user))
                      (:td (:input :type "submit"
                                   :class "button"
                                   :value "Logout")))
                     (t
                      (:td (:input :type "text"
                                   :name "login"
                                   :placeholder "Enter login"))
                      (:td (:input :type "submit"
                                   :class "button"
                                   :value "Login"))))))))))))
