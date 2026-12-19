(defpackage #:mine/app/find-clipboard
  (:use #:cl)
  (:export
   #:*clipboard-copy*
   #:*clipboard-paste*
   #:initialize-clipboard
   #:find-clipboard-copy-command
   #:find-clipboard-paste-command))

(in-package #:mine/app/find-clipboard)

;;; System clipboard command detection (pbcopy/pbpaste on macOS,
;;; clip/Get-Clipboard on Windows and WSL, and wl-clipboard/xclip/xsel
;;; on Unix).
;;;
;;; OS dispatch is done at runtime via UIOP, not via #+ reader
;;; conditionals, so a Linux release built on a non-WSL runner still
;;; detects WSL at runtime and falls through to clip.exe/powershell.exe
;;; rather than xclip/xsel.

(defvar *clipboard-copy* nil)
(defvar *clipboard-paste* nil)

(defparameter +macos-utf8-env+
  (list "LC_CTYPE=UTF-8" "LANG=en_US.UTF-8")
  "Locale overrides for macOS clipboard tools.
App-launched processes can lack a UTF-8 locale, in which case pbcopy may
interpret UTF-8 input bytes as MacRoman.")

(defun %program-available-p (program)
  (handler-case
      (let ((proc (miser-sys:run-program
                   (list "sh" "-c" (format nil "command -v ~A >/dev/null 2>&1" program))
                   :output nil
                   :error nil
                   :wait t
                   :search t)))
        (eql 0 (miser-sys:process-exit-code proc)))
    (error () nil)))

(defun %non-empty-env-p (name)
  (let ((value (uiop:getenv name)))
    (and value (plusp (length value)))))

(defun %wayland-session-p ()
  (or (%non-empty-env-p "WAYLAND_DISPLAY")
      (string-equal (or (uiop:getenv "XDG_SESSION_TYPE") "")
                    "wayland")))

(defun %wsl-p ()
  "True when running inside the Windows Subsystem for Linux."
  (or (%non-empty-env-p "WSL_DISTRO_NAME")
      (%non-empty-env-p "WSL_INTEROP")
      ;; Fallback for WSL1: kernel release string contains "microsoft".
      (ignore-errors
        (with-open-file (s "/proc/sys/kernel/osrelease" :direction ':input)
          (search "microsoft" (read-line s nil "")
                  :test #'char-equal)))))

(defun %find-first-command (candidates)
  (or (find-if (lambda (candidate)
                 (%program-available-p (first candidate)))
               candidates)
      (first candidates)))

(defparameter +windows-copy-script+
  "[Console]::InputEncoding = [System.Text.UTF8Encoding]::new($false); $t = [Console]::In.ReadToEnd(); if ($t.Length -gt 0) { Set-Clipboard -Value $t } else { Set-Clipboard -Value $null }"
  "PowerShell snippet that stores UTF-8 stdin verbatim on the Windows clipboard.")

(defparameter +windows-paste-script+
  "[Console]::OutputEncoding = [System.Text.UTF8Encoding]::new($false); $t = Get-Clipboard -Raw; if ($null -ne $t) { [Console]::Out.Write($t) }"
  "PowerShell snippet that writes the raw Windows clipboard as UTF-8 without adding CRLF.")

(defun find-clipboard-copy-command ()
  (cond
    ((uiop:os-macosx-p)
     (list "/usr/bin/env" (append +macos-utf8-env+ (list "/usr/bin/pbcopy"))))
    ((or (uiop:os-windows-p) (%wsl-p))
     (list "powershell.exe"
           (list "-NoProfile" "-NonInteractive" "-Command" +windows-copy-script+)))
    ((%wayland-session-p)
     (%find-first-command
      (list (list "wl-copy" nil)
            (list "xclip" (list "-selection" "clipboard"))
            (list "xsel" (list "--clipboard" "--input")))))
    (t
     (%find-first-command
      (list (list "xclip" (list "-selection" "clipboard"))
            (list "xsel" (list "--clipboard" "--input"))
            (list "wl-copy" nil))))))

(defun find-clipboard-paste-command ()
  (cond
    ((uiop:os-macosx-p)
     (list "/usr/bin/env" (append +macos-utf8-env+ (list "/usr/bin/pbpaste"))))
    ((or (uiop:os-windows-p) (%wsl-p))
     (list "powershell.exe"
           (list "-NoProfile" "-NonInteractive" "-Command" +windows-paste-script+)))
    ((%wayland-session-p)
     (%find-first-command
      (list (list "wl-paste" (list "--no-newline"))
            (list "xclip" (list "-selection" "clipboard" "-o"))
            (list "xsel" (list "--clipboard" "--output")))))
    (t
     (%find-first-command
      (list (list "xclip" (list "-selection" "clipboard" "-o"))
            (list "xsel" (list "--clipboard" "--output"))
            (list "wl-paste" (list "--no-newline")))))))

(defun initialize-clipboard ()
  (setf *clipboard-copy* (find-clipboard-copy-command)
        *clipboard-paste* (find-clipboard-paste-command))
  (values))
