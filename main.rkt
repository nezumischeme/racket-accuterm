#lang racket/base

(module+ test
  (require rackunit))

(require 
  ffi/com
  (for-syntax racket/base))

(provide with-server
         start-server-in-active-session
         start-server-in-session
         create-atserver-instance
         read-item
         read-next
         write-item
         call-sub
         execute
         get-last-error
         get-last-error-msg
         attr-mark
         value-mark
         sub-value-mark
         in-select)

(define-syntax (with-server stx)
  (syntax-case stx ()
    [(_ (var) body ...)
     #'(let ((var (create-atserver-instance)))
         (com-invoke var "Connect")
         (begin0
           (let () body ...)
           (com-invoke var "Disconnect")))]))

(define (start-server-in-active-session)
  (let* ((accuterm (com-get-active-object "ATWin80.Accuterm"))
         (session (com-get-property accuterm "ActiveSession")))
    (com-invoke session "WriteText" "FTSERVER\r")))

(define (get-session-by-name accuterm session-name)
  ;; We have to loop through sessions until we get to the one with the matching name
  (let ((sessions (com-get-property accuterm "Sessions"))
        (found-session #f))
    (for-each (lambda (session)
                (when (string=? (com-get-property session "Caption") session-name)
                  (set! found-session session)))
              sessions)
    found-session))

(define attr-mark (string (integer->char 254)))
(define value-mark (string (integer->char 253)))
(define sub-value-mark (string (integer->char 252)))

(define (start-server-in-session session-name)
  (let* ((accuterm (com-get-active-object "ATWin80.Accuterm"))
         (session (get-session-by-name accuterm session-name)))
    (com-invoke session "WriteText" "FTSERVER\r")))

(define (create-atserver-instance)
  (com-create-instance "atMVSvr80.Server"))

(define (read-item server file record
                   #:attribute [attribute com-omit]
                   #:value [value com-omit]
                   #:subvalue [subvalue com-omit]
                   #:locked [locked com-omit])
  (com-invoke server "ReadItem" file record attribute value subvalue locked))

(define (call-sub server sub-id #:function [function ""] #:data [data ""])
  (com-invoke server "CallSub" sub-id function data))

(define (execute server command #:data [data com-omit] #:capture [capture #f])
  (if capture
      (com-invoke server "Execute" command data 1)
      (com-invoke server "Execute" command data 0)))

(define (get-last-error server)
  (let ((err (com-get-property server "LastError")))
    (if (= err 0)
        #t
        #f)))

(define (get-last-error-msg server)
  (com-get-property server "LastErrorMsg"))

(define (read-next server file [attribute 0] #:value [v com-omit] #:subvalue [sv com-omit])
  (com-invoke server "ReadNext" file attribute v sv))

(define-sequence-syntax in-select
  (λ () #'in-select/proc)
  (λ (stx)
    (syntax-case stx ()
      [[(id) (_ s-expr file-expr)]
       #'[(id)
          (:do-in
           ([(s) s-expr]
            [(file) file-expr])
           #t
           ([id (read-next s file)])
           (get-last-error s)
           ()
           #t
           #t
           [(read-next s file)])]])))

(define (in-select/proc s file)
  (make-do-sequence
   (λ ()
     (values (λ (id) id)
             (λ (_) (read-next s file))
             (read-next s file)
             (λ (_) (get-last-error s))
             #f
             #f))))

(define (write-item server file record data
                    #:attribute [attribute com-omit]
                    #:value [value com-omit]
                    #:subvalue [subvalue com-omit]
                    #:locked [locked com-omit])
  (com-invoke server "WriteItem" file record data attribute value subvalue locked))

(module+ test
  ;; Any code in this `test` submodule runs when this file is run using DrRacket
  ;; or with `raco test`. The code here does not run when this file is
  ;; required by another module.

  (check-equal? (+ 2 2) 4))

