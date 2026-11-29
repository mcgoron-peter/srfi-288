; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(define (make-condition-type name fields)
  (srfi-35:make-condition-type name
                               &condition
                               (vector->list fields)))

(define-syntax define-condition-type
  (syntax-rules ()
    ((_ name supertype
        (cstr field-name ...)
        predicate?
        (field-name2 accessor) ...)
     (begin
       (srfi-35:define-condition-type name supertype
         predicate?
         (field-name2 accessor) ...)
       (define (cstr field-name ...)
         (letrec-syntax ((property-list
                          (syntax-rules ...* ()
                            ((_ acc ()) acc)
                            ((_ (acc ...*)
                                (%field-name rest ...*))
                             (property-list (acc ...*
                                             (quote %field-name)
                                             %field-name)
                                            (rest ...*))))))
           (property-list (make-condition name)
                          (field-name ...))))))
    ((_ name (cstr field-name ...)
        predicate?
        (field-name2 accessor) ...)
     (define-condition-type name &condition
       (cstr field-name ...)
       predicate?
       (field-name2 accessor) ...))))

(define-condition-type &warning
  (make-warning)
  warning?)

(define (make-external-error)
  (make-condition &error))

(define (external-error? obj)
  (and (condition? obj)
       (condition-has-type? obj &error)))

(define-condition-type &irritants
  (make-irritants-condition irritants)
  irritants-condition?
  (irritants condition-irritants))

(define (make-serious-condition)
  (make-condition &serious))

(define-condition-type &assertion &serious
  (make-assertion-violation)
  assertion-violation?)

(define-condition-type &who
  (make-who-condition who)
  who-condition?
  (who condition-who))

(define (message-condition? obj)
  (and (condition? obj)
       (condition-has-type? obj &message)))

(define (condition-message cond)
  (condition-ref (extract-condition cond &message) 'message))

(define (make-message-condition msg)
  (make-condition &message 'message msg))

(define (raiser meta-who cstr)
  (lambda (who message . irritants)
    (unless (or (symbol? who) (string? who) (not who))
      (raise (condition (make-assertion-violation)
                        (make-who-condition meta-who)
                        (make-message-condition
                         "invalid who: not a string or symbol")
                        (make-irritants-condition
                         (cons who (cons message irritants))))))
    (unless (string? message)
      (raise (condition (make-assertion-violation)
                        (make-who-condition meta-who)
                        (make-message-condition
                         "invalid message: not a string")
                        (make-irritants-condition
                         (cons who (cons message irritants))))))
    (cond
      ((not who)
       (raise (condition (make-message-condition message)
                         (make-irritants-condition irritants)
                         (cstr))))
      (else
       (raise (condition (make-message-condition message)
                         (make-who-condition who)
                         (make-irritants-condition irritants)
                         (cstr)))))))

(define assertion-violation
  (raiser 'assertion-violation make-assertion-violation))
(define external-error
  (raiser 'external-error make-external-error))
