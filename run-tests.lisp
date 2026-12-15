(progn
  (require :asdf)
  (let ((arguments (funcall (find-symbol "COMMAND-LINE-ARGUMENTS" "UIOP"))))
    (dolist (system (list "cl-sse-kit/test" "cl-sse-kit/http-kit-client/test"))
      (funcall (find-symbol "RUN-PROGRAM" "UIOP")
               (append (list "cl-weave" "run" system "--reporter" "spec"
                             "--max-workers" "1" "--test-timeout-ms" "300000"
                             "--fail-with-no-tests")
                       arguments)
               :output t :error-output t))))