(defsystem "aoc2026"
  :description "Advent of code 2026."
  :author "nowl"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("cl-ppcre")
  :serial t
  :components ((:module "src"
                :components ((:file "utils")
                             (:file "package")))))
