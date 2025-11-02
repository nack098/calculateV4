(deftype token-type ()
  '(member :number :operator+ :operator-))

(defstruct token
  token-type
  value)

(defun classify-char (ch)
  (cond
    ((digit-char-p ch) :digit)
    ((char= ch #\+)    :operator+)
    ((char= ch #\-)    :operator-)
    ((char= ch #\Space) :space)
    (t :unknown)))

(defun create-token (type value)
  (make-token :token-type type :value value))

(defun tokenize (input)
  (let ((i 0)
        (len (length input))
        (tokens '()))
    (loop while (< i len)
          for ch = (char input i)
          for ctype = (classify-char ch)
          do
            (cond
              ((eq ctype :digit)
               (let ((start i))
                 (loop while (and (< i len)
                                  (digit-char-p (char input i)))
                       do (incf i))
                 (push (create-token :number
                                     (parse-integer (subseq input start i)))
                       tokens)
                 (decf i)))
              
              ((member ctype '(:operator+ :operator-) :test #'eq)
               (push (create-token ctype (string ch)) tokens))

              ((eq ctype :space) nil)
              
              (t
               (push (create-token :unknown (string ch)) tokens)))
          (incf i))
    (nreverse tokens)))

(defun evaluate (tokens)
  (let ((current-op :operator+)
        (result 0))
    (dolist (tok tokens result)
      (let ((type (token-token-type tok))
            (val (token-value tok)))
        (cond
          ((eq type :operator+)
           (setf current-op :operator+))
          ((eq type :operator-)
           (setf current-op :operator-))
          ((eq type :number)
          (setf result
                (case current-op
                    (:operator+ (+ result val))
                    (:operator- (- result val))))))))))

(defun join-args (x)
    (apply #'concatenate 'string x))

(defun main ()
    (format t "~D~%" (evaluate (tokenize (join-args (rest sb-ext:*posix-argv*))))))

(main)