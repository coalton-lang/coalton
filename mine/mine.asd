;;; mine.asd -- A TUI-based IDE for Coalton and Common Lisp.

;;; Runtime server (no terminal dependency)
(asdf:defsystem "mine/runtime"
  :description "Runtime server for the mine IDE."
  :depends-on ("mine-worker" "coalton" "coalton/xmath" "coalton/graphics"
               "miser-socket" "miser-thread" "miser-concurrency" "miser-gray")
  :defsystem-depends-on ("coalton-asdf")
  :pathname "src/"
  :serial t
  :components
  ((:file "package")

   ;; CL bindings shared by the server and editor
   (:module "bindings"
    :serial t
    :components ((:file "socket")
                 (:file "thread")))

   (:file "runtime/graphics")

   ;; Server side of the protocol
   (:module "protocol"
    :serial t
    :components ((:file "diagnostics")
                 (:file "server")))

   ;; Runtime server (CL side)
   (:module "runtime"
    :serial t
    :components ((:file "eval")
                 (:file "introspect")
                 (:file "asdf")
                 (:file "server-main")
                 (:file "image")))))

;;; Full TUI editor (depends on mine/runtime)
(asdf:defsystem "mine"
  :description "A TUI-based IDE for Coalton and Common Lisp."
  :author "Coalton contributors (https://github.com/coalton-lang/coalton)"
  :license "MIT"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("mine/runtime" "miser-concurrency" "miser-term" "miser-deflate")
  :in-order-to ((asdf:test-op (asdf:test-op "mine-tests")))
  :pathname "src/"
  :serial t
  :components
  ((:file "version")

   ;; Editor bindings and client side of the protocol
   (:module "bindings"
    :serial t
    :components ((:file "process")
                 (:file "terminal")))

   (:module "protocol"
    :serial t
    :components ((:ct-file "wire")
                 (:ct-file "messages")
                 (:ct-file "client")
                 (:ct-file "lifecycle")))

   ;; Shared text layout helpers
   (:module "text"
    :serial t
    :components ((:ct-file "width")
                 (:ct-file "prefix")
                 (:ct-file "wrap")
                 (:ct-file "newline")))

   ;; Terminal abstraction
   (:module "term"
    :serial t
    :components ((:ct-file "color")
                 (:ct-file "escape")
                 (:ct-file "input")
                 (:ct-file "screen")
                 (:ct-file "terminal")))

   ;; Utilities and bindings
   (:module "utils"
    :serial t
    :components ((:ct-file "file-system")))

   ;; Undo tree (no buffer dependency; loaded early so Buffer can embed it)
   (:module "edit-undo"
    :pathname "edit"
    :components ((:ct-file "undo")))

   ;; Text buffer
   (:module "buffer"
    :serial t
    :components ((:ct-file "gap")
                 (:ct-file "buffer")
                 (:ct-file "manager")))

   ;; Syntax core (token, lexer, highlight, indent -- no edit dependency)
   (:module "syntax-core"
    :pathname "syntax"
    :serial t
    :components ((:ct-file "token")
                 (:ct-file "context")
                 (:ct-file "lexer")
                 (:ct-file "highlight")
                 (:ct-file "indent")))

   ;; Editing operations (depends on syntax/indent)
   (:module "edit"
    :serial t
    :components ((:ct-file "cursor")
                 (:ct-file "operations")))

   ;; Paredit (depends on edit/cursor, edit/undo)
   (:module "syntax-paredit"
    :pathname "syntax"
    :serial t
    :components ((:ct-file "paredit")))

   ;; Widget framework
   (:module "widget"
    :serial t
    :components ((:ct-file "types")
                 (:ct-file "focus")
                 (:ct-file "render")
                 (:ct-file "text")
                 (:ct-file "input")
                 (:ct-file "spinner")))

   ;; Find and path completion, which the panes share with the application
   (:module "app-shared"
    :pathname "app"
    :serial t
    :components ((:ct-file "find")
                 (:ct-file "completion")
                 (:ct-file "path-field")))

   ;; Pane implementations (depends on syntax/lexer, syntax/highlight)
   (:module "pane"
    :serial t
    :components ((:ct-file "menubar")
                 (:ct-file "tree")
                 (:ct-file "editor")
                 (:ct-file "repl")
                 (:ct-file "status")
                 (:ct-file "minibuffer")))

   ;; Project management
   (:module "project"
    :serial t
    :components ((:ct-file "asdf-model")
                 (:ct-file "asdf-parser")
                 (:ct-file "asdf-writer")))

   ;; Configuration
   (:module "config"
    :serial t
    :components ((:ct-file "types")
                 (:ct-file "parser")))

   ;; Application entry point
   (:module "app"
    :serial t
    :components ((:ct-file "setup")
                 (:ct-file "help")
                 (:ct-file "tutorial")
                 (:file "find-clipboard")
                 (:ct-file "clipboard")
                 (:ct-file "requests")
                 (:ct-file "quick-result")
                 (:ct-file "check-update")
                 (:ct-file "state")
                 (:file "runtime-session")
                 (:ct-file "layout")
                 (:ct-file "navigation")
                 (:ct-file "quick-result-popup")
                 (:ct-file "debugger-view")
                 (:static-file "CREDITS.txt" :pathname "../../CREDITS.txt")
                 (:ct-file "dialogs")
                 (:ct-file "build")
                 (:ct-file "symbols")
                 (:ct-file "keyboard-debugger")
                 (:ct-file "diagnostic-store")
                 (:ct-file "diagnostics")
                 (:ct-file "mine")
                 (:file "executable")))))
