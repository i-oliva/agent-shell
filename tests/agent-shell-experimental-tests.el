;;; agent-shell-experimental-tests.el --- Tests for agent-shell-experimental -*- lexical-binding: t; -*-

;;; Commentary:
;; Tests for server-initiated `session/push' handling.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'comint)
;; `agent-shell-experimental' only declares what it borrows from these.
(require 'agent-shell)
(require 'agent-shell-experimental)

(defun agent-shell-experimental-tests--push (&optional preceding-output)
  "Return the buffer text after a `session/push' request is handled.

PRECEDING-OUTPUT is inserted first, standing for the turn the push
arrives after.  The shell is faked the way `agent-shell-tests' does it:
a `cat' process the stubbed `shell-maker--process' hands back, so
`shell-maker-insert-end-of-prompt-marker' has a process mark to advance.

A prompt is printed last, and `agent-shell-persistent-prompt-enabled' is bound
on: this covers the shell keeping a prompt at the buffer end, so it says
so rather than inheriting whichever way the default currently points."
  (let* ((agent-shell-persistent-prompt-enabled t)
         (buffer (generate-new-buffer " *agent-shell-push-test*"))
         (fake-process (start-process "fake-agent" buffer "cat")))
    (set-process-query-on-exit-flag fake-process nil)
    (unwind-protect
        (with-current-buffer buffer
          (comint-mode)
          (setq-local comint-prompt-regexp "^Claude> ")
          (when preceding-output
            (insert preceding-output))
          (shell-maker--output-filter fake-process "Claude> ")
          (let ((agent-shell-show-busy-indicator nil)
                (state (list (cons :buffer (current-buffer))
                             (cons :client nil)
                             (cons :heartbeat nil)
                             (cons :active-requests nil)
                             (cons :last-entry-type nil))))
            (cl-letf (((symbol-function 'shell-maker--process) (lambda () fake-process)))
              (agent-shell-experimental--on-session-push-request
               :state state
               :acp-request '((jsonrpc . "2.0") (id . 100) (method . "session/push")))))
          (buffer-string))
      (kill-buffer buffer))))

(ert-deftest agent-shell-experimental-push-inserts-turn-boundary-test ()
  "A `session/push' gives the turn it pushes its own end-of-prompt boundary.

Without one the pushed content runs on from whatever preceded it, and
chat mode, which anchors the agent label on that boundary, renders the
pushed turn under the user's `Me' label (issue 37).

The boundary lands above the prompt waiting for input, which the push
leaves alone: it is where the pushed content renders, and it holds
anything the user has typed and not submitted."
  (should (string-suffix-p "<shell-maker-end-of-prompt>Claude> "
                           (agent-shell-experimental-tests--push
                            "A previous turn's output\n"))))

(ert-deftest agent-shell-experimental-push-boundary-follows-output-test ()
  "The boundary is appended, leaving the preceding turn's output intact."
  (should (string-prefix-p "A previous turn's output\n"
                           (agent-shell-experimental-tests--push
                            "A previous turn's output\n"))))

;; Recorded before the request goes out, so it is there however the
;; agent answers, including not at all.
(ert-deftest agent-shell-experimental--send-steering-adds-to-input-history-test ()
  "A steered prompt lands in the input history, without its properties."
  (with-temp-buffer
    (comint-mode)
    (cl-letf (((symbol-function 'agent-shell--send-request) #'ignore)
              ((symbol-function 'agent-shell--prompt-content-blocks)
               (lambda (text) (list `((type . "text") (text . ,text))))))
      (agent-shell-experimental--send-steering
       :state '((:client . test-client)
                (:session . ((:id . "test-session"))))
       :prompt (propertize "just the filenames" 'face 'bold)))
    (should (equal (ring-elements comint-input-ring)
                   '("just the filenames")))
    (should-not (text-properties-at 0 (ring-ref comint-input-ring 0)))))

;; Attention queues, titles and idle timers all hang off `turn-complete'.
(ert-deftest agent-shell-experimental-push-end-completes-the-turn-test ()
  "The end of a pushed turn answers the push and emits `turn-complete'."
  (let ((events nil)
        (responses nil)
        (state (list (cons :buffer (current-buffer))
                     (cons :client 'test-client)
                     (cons :heartbeat nil)
                     (cons :last-activity-time nil)
                     (cons :usage '((:total-tokens . 7)))
                     (cons :tool-calls nil)
                     (cons :elicitations nil)
                     (cons :active-requests (list '((:method . "session/push") (:id . 100))))
                     (cons :last-entry-type nil))))
    (cl-letf (((symbol-function 'agent-shell--flush-stream-render) #'ignore)
              ((symbol-function 'agent-shell--finish-output) #'ignore)
              ((symbol-function 'agent-shell--collapse-expanded-activity-group) #'ignore)
              ((symbol-function 'agent-shell-heartbeat-stop) #'ignore)
              ((symbol-function 'agent-shell--prompt-queue-process-next)
               (lambda () (push 'queue events)))
              ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
              ((symbol-function 'acp-send-response)
               (lambda (&rest args) (push (map-elt (plist-get args :response) :request-id) responses)))
              ((symbol-function 'agent-shell--emit-event)
               (lambda (&rest args) (push (cons (plist-get args :event) (plist-get args :data)) events))))
      (agent-shell--on-notification
       :state state
       :acp-notification '((method . "session/update")
                           (params . ((update . ((sessionUpdate . "session_push_end"))))))))
    (should (equal responses '(100)))
    (should-not (map-elt state :active-requests))
    ;; Before the queue starts the next turn, or that turn would look over.
    (should (equal (reverse events)
                   '((turn-complete (:stop-reason . "end_turn") (:usage (:total-tokens . 7)))
                     queue)))))

(ert-deftest agent-shell-push-end-reports-how-the-turn-ended-test ()
  "A pushed turn that was stopped or failed does not count as finished work."
  (dolist (case '(("cancelled" turn-complete show-queue)
                  ("failed" error show-queue)
                  ("end_turn" turn-complete next-prompt)))
    (let ((events nil)
          (state (list (cons :buffer (current-buffer))
                       (cons :client 'test-client)
                       (cons :last-activity-time nil)
                       (cons :usage nil)
                       (cons :tool-calls nil)
                       (cons :active-requests (list '((:method . "session/push") (:id . 100))))
                       (cons :last-entry-type nil))))
      (cl-letf (((symbol-function 'agent-shell--flush-stream-render) #'ignore)
                ((symbol-function 'agent-shell--finish-output) #'ignore)
                ((symbol-function 'agent-shell--collapse-expanded-activity-group) #'ignore)
                ((symbol-function 'agent-shell-heartbeat-stop) #'ignore)
                ((symbol-function 'agent-shell--start-idle-timer) #'ignore)
                ((symbol-function 'acp-send-response) #'ignore)
                ((symbol-function 'agent-shell--prompt-queue-process-next)
                 (lambda () (push 'next-prompt events)))
                ((symbol-function 'agent-shell--prompt-queue-display)
                 (lambda (&rest _) (push 'show-queue events)))
                ((symbol-function 'agent-shell--emit-event)
                 (lambda (&rest args)
                   (push (plist-get args :event) events)
                   (when (eq (plist-get args :event) 'turn-complete)
                     (should (equal (map-elt (plist-get args :data) :stop-reason) (car case)))))))
        (agent-shell--on-notification
         :state state
         :acp-notification `((method . "session/update")
                             (params . ((update . ((sessionUpdate . "session_push_end")
                                                   (stopReason . ,(car case)))))))))
      (should (equal (reverse events) (cdr case))))))

;; The same session can be open elsewhere, such as on a phone.
(ert-deftest agent-shell-withdrawn-request-takes-its-prompt-down-test ()
  "`$/cancel_request' settles the permission or form it names, and no other."
  (let* ((permissions nil)
         (forms nil)
         (state (list (cons :buffer (current-buffer))
                      (cons :client 'test-client)
                      (cons :last-activity-time nil)
                      (cons :tool-calls '(("call-1" . ((:permission-request-id . 5)))
                                          ("call-2" . ((:title . "no prompt"))))))))
    (cl-letf (((symbol-function 'agent-shell--send-permission-response)
               (lambda (&rest args)
                 (push (list (plist-get args :request-id) (plist-get args :tool-call-id)
                             (plist-get args :cancelled))
                       permissions)))
              ((symbol-function 'agent-shell-elicitation--respond)
               (lambda (&rest args)
                 (push (list (plist-get args :id) (plist-get args :action)) forms))))
      (dolist (id '(5 9))
        (agent-shell--on-notification
         :state state
         :acp-notification `((method . "$/cancel_request")
                             (params . ((requestId . ,id)))))))
    (should (equal permissions '((5 "call-1" t))))
    (should (equal forms '((9 cancel))))))

(provide 'agent-shell-experimental-tests)

;;; agent-shell-experimental-tests.el ends here
