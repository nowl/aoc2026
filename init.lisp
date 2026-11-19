(pushnew (uiop:getcwd) asdf:*central-registry* :test #'equal)

(asdf:load-system "aoc2026" :force t)
