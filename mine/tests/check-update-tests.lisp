(in-package #:mine-tests)

(defun check-release-tag-accepts-version-spellings ()
  (dolist (version (list "0.1.6" "v0.1.6" "mine-v0.1.6" (format nil " 0.1.6~%")))
    (let ((tag (update::release-tag version)))
      (%check (string= "mine-v0.1.6" tag) "Version ~S became release tag ~S" version tag))))

(defun check-update-check-compares-latest-mine-release ()
  (let ((releases (coalton:Some "[{\"tag_name\": \"v0.2.0\"}, {\"tag_name\": \"mine-v0.1.7\"},
                                  {\"tag_name\": \"mine-v0.1.6\"}]")))
    (%check (update:update-available? (update::update-check-result "0.1.6" releases))
            "Mine did not find a newer release")
    (%check (eq update:UpdateCurrent (update::update-check-result "0.1.7" releases))
            "Mine did not recognize its own release as the latest")
    (dolist (unusable (list coalton:None
                            (coalton:Some "[{\"tag_name\": \"v0.2.0\"}]")
                            (coalton:Some "[{\"tag_name\": \"mine-v0.1")))
      (%check (eq update:UpdateCheckFailed (update::update-check-result "0.1.6" unusable))
              "Mine found a release in ~S" unusable))))

(defun check-update-check-runs-in-background ()
  (let ((mine/version:*mine-version* "0.1.6")
        (disabled (%test-state))
        (enabled (mine/app/state:mine-state-new
                  (mine/config/parser::%make-config '(:check-for-updates t))))
        (screen (mine/term/screen:screen-new 80 24))
        (mailbox (miser-concurrency:make-mailbox))
        (previous-mailbox term::*terminal-input-mailbox*)
        (state-while-fetching nil))
    (flet ((update-state (state)
             (coalton/cell:read (mine/app/state:get-update-check-state state))))
      ;; Assign rather than bind, because the check wakes the UI from another thread.
      (setf term::*terminal-input-mailbox* mailbox)
      (unwind-protect
           (%call-with-replaced-runtime-function
            'update::%fetch-releases
            (lambda ()
              (setf state-while-fetching (update-state enabled))
              (coalton:Some "[{\"tag_name\": \"mine-v99.0.0\"}]"))
            (lambda ()
              (app::start-update-check! disabled)
              (app::start-update-check! enabled)
              (loop :repeat 2
                    :do (%check (miser-concurrency:receive-message mailbox :timeout 5)
                                "The UI was not woken when the update check changed state"))))
        (setf term::*terminal-input-mailbox* previous-mailbox))
      (%check (eq update:UpdateNotChecked (update-state disabled))
              "Mine checked for updates without permission")
      (%check (eq update:UpdateChecking state-while-fetching)
              "Mine did not show that it was checking for updates")
      (app::render-welcome enabled screen (wt:Rect 0 0 80 24))
      (%check (loop :for y :below 24
                    :thereis (search "mine-v99.0.0"
                                     (coerce (loop :for x :below 80
                                                   :collect (mine-tests/editor-layout::screen-cell-character
                                                             screen x y))
                                             'string)))
              "The welcome screen did not show the new release"))))
