; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

#!r6rs
(import (except (rnrs) define-condition-type
                       assertion-violation
                       error)
        (srfi :288) (srfi :64))

(test-begin "SRFI 288")

(test-begin "base")
(let-values (((type cstr predicate accessors)
              (make-condition-type 'my-condition '#(a b c d))))
  (test-assert "type is rtd" (record-type-descriptor? type))
  (test-eq "record name" 'my-condition (record-type-name type))
  (test-assert "record is generative" (record-type-generative? type))
  (let ((value (cstr 0 1 2 3)))
    (test-assert "value satisfies predicate" (predicate value))
    (test-assert "value is condition" (condition? value))
    (test-assert "value satisfies predicate from rtd"
                 ((record-predicate type) value))
    (test-assert "value is record" (record? value))
    (test-eqv "rtd is type" type (record-rtd value))
    (test-eqv "slot 0" 0 ((vector-ref accessors 0) value))
    (test-eqv "slot 1" 1 ((vector-ref accessors 1) value))
    (test-eqv "slot 2" 2 ((vector-ref accessors 2) value))
    (test-eqv "slot 3" 3 ((vector-ref accessors 3) value))
    (let ((compound (condition value (make-external-error))))
      (test-assert "compound condition satisfies predicate"
                   (predicate compound))
      (test-assert "compound condition is other condition"
                   (external-error? compound))
      (test-eqv "slot 0, compound" 0 ((vector-ref accessors 0) compound))
      (test-eqv "slot 1, compound" 1 ((vector-ref accessors 1) compound))
      (test-eqv "slot 2, compound" 2 ((vector-ref accessors 2) compound))
      (test-eqv "slot 3, compound" 3 ((vector-ref accessors 3) compound))
      (let ((simple (simple-conditions compound)))
        (test-assert "has simple condition"
                     (predicate (list-ref simple 0)))))))

(define-condition-type &foo
  (foo bar baz)
  foo?
  (bar foo-bar)
  (baz foo-baz))

(test-assert "syntactically defined condition satisfies predicate"
             (foo? (foo 1 2)))
(test-equal "accessor 1"
            1
            (foo-bar (foo 1 2)))
(test-equal "accessor 2"
            2
            (foo-baz (foo 1 2)))
(let ((comp (condition (make-warning) (foo 1 2))))
  (test-assert "compound condition is condition"
               (condition? comp))
  (test-assert "compound condition is foo?"
               (foo? comp))
  (test-equal "accessor 1"
              1
              (foo-bar comp))
  (test-equal "accessor 2"
              2
              (foo-baz comp)))

(define (raiser-tester name predicate raiser who msg irritants)
  (test-assert
   name
   (guard (x (else (and (predicate x)
                        (message-condition? x)
                        (equal? (condition-message x) msg)
                        (cond
                          ((not who) (not (who-condition? x)))
                          ((procedure? who)   ; No procedure equality
                           (procedure? (condition-who x)))
                          (else (and (who-condition? x)
                                (equal? (condition-who x) who))))
                        (and (irritants-condition? x)
                             (equal? (condition-irritants x)
                                     irritants)))))
     (apply raiser who msg irritants)
     #f)))

(raiser-tester "assertion violation with who"
               assertion-violation? assertion-violation
               'test "asdf" '(1 2 3 4))
(raiser-tester "external error with who"
               external-error? external-error
               'test "asdf" '(1 2 3 4))

(raiser-tester "assertion violation without who,"
               assertion-violation? assertion-violation
               #f "asdf" '(1 2 3 4))
(raiser-tester "external error without who,"
               external-error? external-error
               #f "asdf" '(1 2 3 4))

(raiser-tester "assertion violation with string who,"
               assertion-violation? assertion-violation
               "string" "asdf" '(1 2 3 4))
(raiser-tester "external error with string who,"
               external-error? external-error
               "string" "asdf" '(1 2 3 4))

(raiser-tester "assertion violation with procedure who,"
               assertion-violation? assertion-violation
               car "asdf" '(1 2 3 4))
(raiser-tester "external error with procedure who,"
               external-error? external-error
               car "asdf" '(1 2 3 4))

(raiser-tester "assertion violation with string who, no irritants"
               assertion-violation? assertion-violation
               "string" "asdf" '())
(raiser-tester "external error with string who, no irritants"
               external-error? external-error
               "string" "asdf" '())

(test-end "base")

(test-end "SRFI 288")
