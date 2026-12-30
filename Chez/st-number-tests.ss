;;; FILE: "st-number-tests.scm"
;;; IMPLEMENTS: Unit tests for st-number.scm
;;; AUTHOR: Ken Dickey
;;; DATE: 14 June 2016

(define (setup-st-number)   #f)
(define (cleanup-st-number) #f)

(add-test-suite 'st-number
                setup-st-number
                cleanup-st-number)

(add-equal-test 'st-number
  (+ 2 3)
  (perform:with: 2 '+ 3)
  "2 + 3")

(add-equal-test 'st-number
  (* 2 3)
  (perform:with: 2 '* 3)
  "2 * 3")

(add-equal-test 'st-number
  (/ 2 3)
  (perform:with: 2 '/ 3)
  "2 / 3")

(add-equal-test 'st-number
  (- 2 3)
  (perform:with: 2 '- 3)
  "2 - 3")

(add-equal-test 'st-number
  #t
  (perform:with: 2 'isKindOf: Number)
  "2 isKindOf: Number")

(add-equal-test 'st-number
  #f
  (perform:with: 1/2 'isKindOf: Integer)
  "1/2 isKindOf: Integer")

(add-equal-test 'st-number
  #t
  (perform:with: 1/2 'isKindOf: Magnitude)
  "1/2 isKindOf: Magnitude")

(add-equal-test 'st-number
  "3r1200201"
  ($: 1234 'printStringRadix: 3)
  "1234 printStringRadix: 3")

(add-equal-test 'st-number
  "(12r3 +12r44A i)"
  ($: 3+634i 'printStringRadix: 12)
  "(3 + 634 i) printStringRadix: 12")

;; NOTE: r6rs Scheme only supports radix 1,8,10,16
;;  Smalltalk radix values range 2..36
;;  ChezScheme also supports this range

 (add-equal-test 'st-number
  "2r10011010010"b
  ($: 1234 'printStringRadix: 2)
  "1234 printStringRadix: 2")

 (add-equal-test 'st-number
  "8r2322"
  ($: 1234 'printStringRadix: 8)
  "1234 printStringRadix: 8")

 (add-equal-test 'st-number
  "10r1234"
  ($: 1234 'printStringRadix: 10)
  "1234 printStringRadix: 10")

 (add-equal-test 'st-number
  "16r4D2"
  ($: 1234 'printStringRadix: 16)
  "1234 printStringRadix: 16")



(add-equal-test 'st-number
  "6"
  (perform: (* 2 3) 'printString)
  "(* 2 3) printString")

(add-equal-test 'st-number
  "2/3"
  (perform: (/ 2 3) 'printString)
  "(/ 2 3) printString")

(add-equal-test 'st-number
  "0+2i"
  (perform: (sqrt -4) 'printString)
  "(sqrt -4) printString")

(add-equal-test 'st-number
  "2.3"
  (perform: 2.3 'printString)
  "2.3 printString")



;; @@@FIXME: many more tests needed!!

;;;			--- E O F ---			;;;
