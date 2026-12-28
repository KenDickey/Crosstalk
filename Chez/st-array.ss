#!r6rs
;;; File: "st-Array.ss"
;;; IMPLEMENTS: Array, ByteArray
;;; LANGUAGE: Scheme (R6RS; Chez Scheme)
;;; AUTHOR: Ken Dickey
;;; DATE: April 2025

;; (load "st-core-classes.ss")
;; (load "st-core-methods.ss")
;; (load "st-collection.ss")

(define Array
  (newSubclassName:iVars:cVars:
   ArrayedCollection
   'Array st-nil st-nil)
)
(primAddArrayAccessors:start:at:atput:length:
 st-array-behavior 0 ivar-ref ivar-set! array-length)
(rebase-mdict! Array st-array-behavior)

(define ByteArray
  (newSubclassName:iVars:cVars:
   ArrayedCollection
   'ByteArray st-nil st-nil)
  )
(primAddArrayAccessors:start:at:atput:length:
 st-bytearray-behavior 0 bytearray-ref bytearray-set! bytearray-length)
(rebase-mdict! ByteArray st-bytearray-behavior)

;;;======================================================

;;; Helpers

;;(define (vector-for-each proc vec)
;;  (for-each proc (vector->list vec)))

(define (bytearray-for-each proc bvec)
  (let ( (size (bytearray-length bvec)) )
    (let loop ( (index 0) )
      (when (< index size)
        (proc (bytearray-ref bvec index))
        (loop (+ 1 index)))
      ) ) )

(addSelector:withMethod:
     Set
     'init:
     (lambda (self size)
       ;; make large enough to hold size elts
       ;; without growing -- see #fullCheck
       (let ( (initialSize
               (if (<= size 0)
                   1
                   (floor (/ (* (+ size 1) 4) 3))))
            )
         (superPerform: self 'initialize)
         (perform:with: self 'tally: 0)
         (perform:with: self
                        'array:
                        (perform:with: Array 'new: initialSize))
         self))
)

(addSelector:withMethod:
     Set
     'grow ;; private
     (lambda (self)
       (let* ( (old-array  (perform: self 'array))
               (array-size (perform: old-array 'size))
               (new-size (+ array-size (max array-size 2)))
               (new-array
                  (perform:with: Array 'new: new-size))
             )
         (perform:with: self 'array: new-array)
         (perform:with: self 'tally: 0)
         (perform:with: old-array
                        'do:
                        (lambda (elt)
                          (unless (st-nil? elt)
                            (perform:with: self
                                           'noCheckAdd:
                                           elt))))
         self)))


;;; Smalltalk Arrays are WRAPPED Scheme Vectors

(addSelector:withMethod:
     Array
     'asSet
     (lambda (self)
       (let* ( (vec (st-obj-data self))
               (newSet
                (perform:with: Set
                              'new: (vector-length vec)))
             )
         (vector-for-each
          (lambda (elt)
            (unless (st-nil? elt)
              (perform:with: newSet 'add: elt)))
          vec)
         newSet)))

(addSelector:withMethod:
     Array
     'asIdentitySet
     (lambda (self)
       (let* ( (vec (st-obj-data self))
               (newSet
                (perform:with: IdentitySet
                               'new: (vector-length vec)))
            )
         (vector-for-each
          (lambda (elt)
            (unless (st-nil? elt)
              (perform:with: newSet 'add: elt)))
          vec)
         newSet)))

(perform:with:
     Array
     'comment:
     "I present an ArrayedCollection whose elements are objects."
)

(perform:with:
     Array
     'category: 'Collections-Arrayed)

(addSelector:withMethod:
     Array
     'is:
     (lambda (self symbol)
       (or (eq? symbol 'Array)
           (superPerform:with: self 'is: symbol))))

(addSelector:withMethod:
     Array
     'size
     (lambda (self)
       (vector-length (st-obj-data self))))

(addSelector:withMethod:
     Array
     'basicSize
     (lambda (self)
       (vector-length (st-obj-data self))))

(addSelector:withMethod:
     (class Array)
     'basicNew:
     (lambda (self size)
       (make-st-array Array (make-vector size st-nil))))

(addSelector:withMethod:
     (class Array)
     'new:
     (lambda (self size)
       (perform: (perform:with: self 'basicNew: size)
                 'initialize)))

(addSelector:withMethod:
     (class Array)
     'new
     (lambda (self)
       (make-st-array Array empty-vector)))

(addSelector:withMethod:
     (class Array)
     'with:
     (lambda (self anObject)
       (make-st-array Array (vector anObject))))

(addSelector:withMethod:
     (class Array)
     'with:with:
     (lambda (self obj1 obj2)
       (make-st-array Array (vector obj1 obj2))))

(addSelector:withMethod:
     (class Array)
     'with:with:with:
     (lambda (self obj1 obj2 obj3)
       (make-st-array Array (vector obj1 obj2 obj3))))

(addSelector:withMethod:
     (class Array)
     'with:with:with:with:
     (lambda (self obj1 obj2 obj3 obj4)
       (make-st-array Array (vector obj1 obj2 obj3 obj4))))

(addSelector:withMethod:
     (class Array)
     'withAll:
     (lambda (self aCollection)
       (let ( (elts st-nil) )
         (perform:with: aCollection
                       'do:
                       (lambda (elt)
                         (set! elts (cons elt elts))))
         (make-st-array Array (list->vector (reverse elts))))))

(addSelector:withMethod:
     Array
     'do:
     (lambda (self aBlock)
       (vector-for-each aBlock (st-obj-data self))
         self))

(addSelector:withMethod:
     Array
     'printOn:
     (lambda (self port)
       (display "#( " port)
       (vector-for-each
        (lambda (each)
          ($: each 'printOn: port)
          (display " " port))
        (st-obj-data self))
       (display ")" port))
)

(addSelector:withMethod:
     Array
     'select:
     (lambda (self predicate?)
       (let ( (results st-nil)
              (vec (st-obj-data self))
            )
         (vector-for-each
          (lambda (each)
            (when (predicate? each)
              (set! results (cons each results))))
          vec)
         (make-st-array Array (list->vector (reverse results)))))
)

(addSelector:withMethod:
     Array
     'detect:  ;; here for testing
     (lambda (self predicate?)
       (let* ( (vec (st-obj-data self))
               (myLen (vector-length vec))
               (result #f)
            )
         (let loop ( (index 0) )
           (when (< index myLen)
            (if (predicate? (vector-ref vec index))
                (set! result #t)
                (loop (+ 1 index)))))
         result))
)

(addSelector:withMethod:
     Array
     'asArray
     (lambda (self) ;; called by subclasses
       (if (eq? (class self) Array)
           self
           (superPerform:with: self 'asArray))))

(addSelector:withMethod:
     Array
     'asString
     (lambda (self)
       (list->string
        (map integer->char (vector->list (st-obj-data self))))))

(addSelector:withMethod:
     Array
     'swap:with:
     (lambda (self oneIndex anotherIndex)
       (let* ( (vec (st-obj-data self))
               (index1 (- oneIndex 1)) ;; Scheme 0-based
               (index2 (- anotherIndex 1)) ;; ST 1 based
               (elt1 (vector-ref self index1))
               (elt2 (vector-ref self index2))
             )
         (vector-set! vec index2 elt1)
         (vector-set! vec index1 elt2)
         self)))

;;; Smalltalk ByteArrays are WRAPPED Scheme Bytevectors

(addSelector:withMethod:
     ByteArray
     'is:
     (lambda (self symbol)
       (or (eq? symbol 'ByteArray)
           (superPerform:with: self 'is: symbol))))

(perform:with:
     ByteArray
     'comment:
"I present an ArrayedCollection whose elements are integers between 0 and 255."
)

(perform:with:
     ByteArray
     'category: 'Collections-Arrayed)

(addSelector:withMethod:
     (class ByteArray)
     'basicNew:
     (lambda (self size)
       (make-st-bytearray ByteArray empty-bytevector)))

(addSelector:withMethod:
     (class ByteArray)
     'new:
     (lambda (self size)
       (perform:with: self 'basicNew: size)))

(addSelector:withMethod:
     (class ByteArray)
     'new 
     (lambda (self)
       (perform:with: self 'basicNew: 0)))

(addSelector:withMethod:
     (class ByteArray)
     'withAll:
     (lambda (self aCollection)
       (let* ( (size (perform: aCollection 'size))
               (bvec (make-bytevector size 0))
               ;; cache constant method
               (at: (primLookup: (behavior aCollection) 'at:))
             )
         (let loop ( (index 0) )
           (when (< index size) ;; Scheme 0 based
             (bytevector-set!
                  bvec
                  index
                  (at: aCollection (+ 1 index))) ;; ST 1 based
             (loop (+ index 1)))
           (make-st-bytearray ByteArray bvec)))))

(addSelector:withMethod:
     ByteArray
     'basicSize
     (lambda (self)
       (bytevector-length (st-obj-data self))))

(addSelector:withMethod:
     ByteArray
     'printOn:
     (lambda (self port)
       (display "#[ " port)
       (bytearray-for-each
        (lambda (each)
          ($: each 'printOn: port)
          (display " " port))
        (st-obj-data self))
       (display "]" port))
)

(addSelector:withMethod:
     ByteArray
     'do:
     (lambda (self aBlock)
       (bytearray-for-each aBlock (st-obj-data self))
       self))


(addSelector:withMethod:
     ByteArray
     'asByteArray
     (lambda (self) self))

(addSelector:withMethod:
     ByteArray
     'asString
     (lambda (self)
       (let* ( (bvec (st-obj-data self))
               (strLen (bytearray-length bvec))
               (result (make-string strLen #\space))
             )
         (let loop ( (index 0) )
           (when (< index strLen)
             (string-set! result
                          index
                          (integer->char (bytearray-ref bvec index)))
             (loop (+ index 1))))
         result))
     )

'st-array

;;;			--- E O F ---			;;;
