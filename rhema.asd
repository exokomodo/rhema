;;;; rhema.asd — Composable ASDF systems for Rhema

(defsystem :rhema
  :description "Lean, composable Common Lisp stratified Datalog, transactional store, socket REPL, and MCP library"
  :version "0.2.0"
  :license "CC0-1.0"
  :depends-on (:uiop)
  :serial t
  :components ((:module "src"
                :components ((:file "package")
                             (:file "datalog")
                             (:file "rollback")
                             (:file "server")
                             (:file "mcp"))))
  :in-order-to ((test-op (test-op :rhema/tests))))

(defsystem :rhema/dron
  :description "S-expression DRON codec and store persistence for Rhema"
  :version "0.2.0"
  :license "CC0-1.0"
  :depends-on (:rhema)
  :serial t
  :components ((:module "src"
                :components ((:file "dron")))))

(defsystem :rhema/obsidian
  :description "Obsidian Markdown vault exporter and importer for Rhema stores"
  :version "0.2.0"
  :license "CC0-1.0"
  :depends-on (:rhema)
  :serial t
  :components ((:module "src"
                :components ((:file "obsidian")))))

(defsystem :rhema/clython
  :description "Dynamic bridge between Rhema and exokomodo/clython"
  :version "0.2.0"
  :license "CC0-1.0"
  :depends-on (:rhema)
  :serial t
  :components ((:module "src"
                :components ((:file "clython-bridge")))))

(defsystem :rhema/tests
  :description "Test suite for Rhema"
  :version "0.2.0"
  :license "CC0-1.0"
  :depends-on (:rhema :rhema/dron :rhema/obsidian :rhema/clython)
  :serial t
  :components ((:module "tests"
                :components ((:file "rhema-tests"))))
  :perform (test-op (o c)
             (symbol-call :rhema.tests :run-tests)))
