(defpackage #:reblocks-tests/commands
  (:use #:cl
        #:rove)
  (:import-from #:reblocks/commands
                #:create-command))
(in-package #:reblocks-tests/commands)


(deftest test-create-command
  (testing "Function create-command should return a plist with a JSON-rpc method call"
    (let ((result (create-command :update-widget
                                  :widget "some-string"
                                  :dom-id 42)))
      (testing "Now we'll check the structure of the response"
        (let ((params (getf result :|params|)))
          (ok (equal (getf result :|jsonrpc|) "2.0"))
          (ok (eq (getf result :|method|) :|updateWidget|))
          (ok (equal (getf params :|widget|) "some-string"))
          (ok (eql (getf params :|domId|) 42)))))))
