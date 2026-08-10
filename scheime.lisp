(defconstant +left-paren+ #\()
(defconstant +right-paren+ #\))

(declaim (ftype function evaluate-parsed-tokens))
(declaim (ftype function run-script))

(defun primitive-add (&rest arguments)
    (let ((sum 0))
        (dolist (argument arguments)
            (setf sum (+ sum argument)))
        sum))
(defun primitive-subtraction (&rest arguments)
    (let ((difference (car arguments))
          (rest (cdr arguments)))
        (dolist (argument rest)
            (setf difference (- difference argument)))
        difference))
(defun primitive-multiplication (&rest arguments)
    (let ((product 1))
        (dolist (argument arguments)
            (setf product (* product argument)))
        product))
(defun primitive-division (&rest arguments)
    (let ((result (car arguments))
          (rest (cdr arguments)))
        (dolist (argument rest)
            (setf result (/ result argument)))
        result))
(defun primitive-expt (a b) (expt a b))

(defun primitive-equality (&rest arguments) (apply #'= arguments))
(defun primitive-less-than (&rest arguments) (apply #'< arguments))
(defun primitive-greater-than (&rest arguments) (apply #'> arguments))
(defun primitive-l-t-e-t (&rest arguments) (apply #'<= arguments))
(defun primitive-g-t-e-t (&rest arguments) (apply #'>= arguments))

(defun primitive-car (lst) (car lst))
(defun primitive-cdr (lst) (cdr lst))
(defun primitive-cons (a b) (cons a b))
(defun primitive-list (&rest arguments) arguments)
(defun primitive-null? (x) (null x))
(defun primitive-eq? (a b) (eql a b))

(defun special-quote (operands) (car operands))
(defun special-eval (operands) (evaluate-parsed-tokens (evaluate-parsed-tokens (car operands))))
(defun special-if (arguments) 
    (unless (= (length arguments) 3)
        (error "if expects exactly 3 operands"))
    (let ((condition-check (first arguments))
          (then-do (second arguments))
          (else-do (third arguments)))
       (if (evaluate-parsed-tokens condition-check)
            (evaluate-parsed-tokens then-do)
            (evaluate-parsed-tokens else-do))))

(defun special-lambda (arguments)
    (unless (= (length arguments) 2)
        (error "lambda expects exactly 2 operands"))
    (list :lambda
          (first arguments)
          (second arguments)))

(defun special-display (arguments)
    (dolist (arg arguments)
  (print (evaluate-parsed-tokens arg))))

(defparameter *user-environment* nil)

(defun special-define (arguments)
    (unless (= (length arguments) 2)
        (error "define expects exactly 2 operands"))
    (let ((def-symbol (first arguments))
          (def-code (evaluate-parsed-tokens (second arguments))))
        (setf *user-environment* (cons (cons def-symbol def-code) *user-environment*))
        def-code))
(defparameter *special-environment*
    `(((#\q #\u #\o #\t #\e) . ,#'special-quote)
      ((#\e #\v #\a #\l) . ,#'special-eval)
      ((#\i #\f) . ,#'special-if)
      ((#\d #\e #\f #\i #\n #\e) . ,#'special-define)
      ((#\l #\a #\m #\b #\d #\a) . ,#'special-lambda)
      ((#\d #\i #\s #\p #\l #\a #\y) . ,#'special-display)))
(defparameter *primitive-environment*
  `(((#\+) . ,#'primitive-add)
    ((#\*) . ,#'primitive-multiplication)
    ((#\/) . ,#'primitive-division)
    ((#\-) . ,#'primitive-subtraction)
    ((#\e #\x #\p #\t) . ,#'primitive-expt)
    ((#\=) . ,#'primitive-equality)
    ((#\<) . ,#'primitive-less-than)
    ((#\>) . ,#'primitive-greater-than)
    ((#\< #\=) . ,#'primitive-l-t-e-t)
    ((#\> #\=) . ,#'primitive-g-t-e-t)
    ((#\c #\a #\r) . ,#'primitive-car)
    ((#\c #\d #\r) . ,#'primitive-cdr)
    ((#\c #\o #\n #\s) . ,#'primitive-cons)
    ((#\l #\i #\s #\t) . ,#'primitive-list)
    ((#\n #\u #\l #\l #\?) . ,#'primitive-null?)
    ((#\e #\q #\?) . ,#'primitive-eq?)
    ((#\p #\i) . 3.14159265359)
    ((#\u #\n #\c #\i #\a) . 0.08333333333)))

(defmacro flush-current (curr-token token-list)
    `(unless (null ,curr-token)
        (setf ,token-list (cons (reverse ,curr-token) ,token-list))
        (setf ,curr-token nil)))

(defun tokenize-string (string)
    (let ((tokens nil)
        (current-token nil))

    (dotimes (index (length string))
        (let ((current-char (char string index)))
                
        (cond ((or (char= current-char +left-paren+) (char= current-char +right-paren+))
                (flush-current current-token tokens)
                (setf tokens (cons current-char tokens)))
                
            ((char= current-char #\space)
                (flush-current current-token tokens))

            (t (setf current-token (cons current-char current-token))))))
        
    (flush-current current-token tokens)
    (reverse tokens)))

(defun list-parser (ordered-list)
    (let ((current-token (car ordered-list))
        (remaining-tokens (cdr ordered-list)))
        
        (cond ((eql current-token +left-paren+)
                  (let ((parsed-list nil)
                    (rest remaining-tokens))
                      
                      (loop until (eql (car rest) +right-paren+) do
                            (multiple-value-bind (parsed-expression new-rest)
                                (list-parser rest)
                                (setf parsed-list (cons parsed-expression parsed-list))
                                (setf rest new-rest)))
                      (setf rest (cdr rest))
                      (setf parsed-list (reverse parsed-list))
                      (values parsed-list rest)))
              
              ((eql current-token +right-paren+)
                  (error "Unexpected )"))
              
              (t  (values current-token remaining-tokens))))) ;;It took me 30 minutes to write my first 45 lines of C. Why did this take 3 days?

(defun lookup-item (token environment)
    ;;Find key
    (cond ((null environment)
              (values nil nil))
          ((equal token (car (car environment)))
              (values (cdr (car environment)) t))
          (t (lookup-item token (cdr environment))))) ;;First function that didn't take 20 Ma.

(defun realize-list (newlist)
    (let ((token (parse-integer (coerce newlist 'string) :junk-allowed t)))
        (if token 
            (values token :literal)
            (multiple-value-bind (value found-p)
                            (lookup-item newlist *user-environment*)
                            (if found-p
                                (values value :user)
                                (multiple-value-bind (value found-p)
                                    (lookup-item newlist *special-environment*)
                                    (if found-p
                                        (values value :special)
                                        (multiple-value-bind (value found-p)
                                                (lookup-item newlist *primitive-environment*)
                                                (if found-p
                                                    (values value :primitive)
                                                    (error "Could not find token."))))))))))

(defun evaluate-parsed-tokens (even-more-data)
    (if (listp (car even-more-data))
            (let* ((operator (car even-more-data))
            (operands (cdr even-more-data)))
           (multiple-value-bind (value tag)
                (realize-list operator)
                          (case tag
                              (:literal
                               (error "We can't evaluate a literal!"))
                              (:primitive
                               (apply value (mapcar #'evaluate-parsed-tokens operands)))
                              (:special
                                (funcall value operands))
                              (:user
                                (if (eq (first value) :lambda)
                                    (let ((parameters (second value))
                                          (body (third value))
                                          (valu (mapcar #'evaluate-parsed-tokens operands))
                                          (old-environment *user-environment*))
                             (setf *user-environment* (append (pairlis parameters valu) old-environment)) ;;barely understood this
                             (unwind-protect
                             (evaluate-parsed-tokens body)
                             (setf *user-environment* old-environment)))))
                              (t (error "You did something wrong.")))))
        (multiple-value-bind (value tag)
            (realize-list even-more-data)
            (case tag
                (:literal
                    value)
                (:primitive
                    value)
                (:special
                    (error "Cannot evaluate a special builtin in isolation."))
                (:user
                    value)
                (t (error "You did something very wrong."))))))


(defun scheime (string)
    (evaluate-parsed-tokens (list-parser (tokenize-string string))))

(defun scheimerepl ()
    (loop 
     (format t "SCHEIME> ")
     (finish-output)
     (let ((line (read-line nil nil)))
         (when (or (null line) (string= line ":quit"))
               (format t "Thank you for using SCHEIME VHEI 1!~%")
               (return))
         (unless (string= line "")
            (handler-case
                (format t "~A~%" (scheime line))
            (error (e)
                (format t "Error: ~A~%" e)))))))

(defun run-script (filename)
    (with-open-file (stream filename)
            (loop for line = (read-line stream nil nil)
                  while line
                  unless (string= line "")
                  do (scheime line))))

(defun main ()
  (let ((args (cdr sb-ext:*posix-argv*)))
    (if args
        (progn (run-script (first args))
                   (format t "~%")
                   (scheimerepl))
        (scheimerepl))))

(main)