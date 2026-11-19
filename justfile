run DAY:
	sbcl --eval "(pushnew :cli *features*)" \
	  --load init.lisp --load src/day{{DAY}}.lisp --eval "(quit)"

debug DAY:
	sbcl --eval "(progn (pushnew :cli *features*) (pushnew :debug *features*))" \
	  --load init.lisp --load src/day{{DAY}}.lisp --eval "(quit)"

debug-test DAY:
	sbcl --eval "(progn (pushnew :debug *features*))" \
	  --load init.lisp --load src/day{{DAY}}.lisp --eval "(quit)"
