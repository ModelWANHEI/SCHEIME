(load "scheime.lisp")

(sb-ext:save-lisp-and-die
 "scheime.exe"
 :toplevel #'main
 :executable t)