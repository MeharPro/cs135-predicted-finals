#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 9 (write on Sun Dec 13)
;; Solution code
;; Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1B 2E 3C 4A 5D 6E 7B 8D 9C 10A 11E 12C 13B 14D 15A 16E 17C 18A 19B 20D 21C 22B 23D
;;

;; MC1: the first step simplifies the right-hand side of the first definition:
;; (define a (+ 2 3)) => (define a 5)  -> B
(define a (+ 2 3))
(define b (* a 2))
(check-expect a 5)
(check-expect (- b a) 5)

;; MC2: only (sqrt 8) is inexact  -> E
(check-expect (inexact? (/ 2 3)) false)
(check-expect (inexact? (sqrt 25)) false)
(check-expect (inexact? (expt 2 -1)) false)
(check-expect (inexact? (quotient 7 2)) false)
(check-expect (inexact? (sqrt 8)) true)
(check-within (sqrt 8) 2.828 0.001)

;; MC3  -> C
(check-expect (rest (rest (list (list 1 2) 3 (list 4) empty))) (list (list 4) empty))

;; MC4: filter (linear) on the rest in every application -> quadratic  -> A
(define (count-smaller lst)
  (cond [(empty? lst) empty]
        [else (cons (length (filter (lambda (x) (< x (first lst))) (rest lst)))
                    (count-smaller (rest lst)))]))
(check-expect (count-smaller (list 3 1 4 1 5)) (list 2 0 1 0 0))
;; elements examined by filter: (n-1) + (n-2) + ... + 0 = n(n-1)/2
(define (filter-work lst)
  (cond [(empty? lst) 0]
        [else (+ (length (rest lst)) (filter-work (rest lst)))]))
(check-expect (filter-work (build-list 10 add1)) 45)
(check-expect (filter-work (build-list 20 add1)) 190)

;; MC6: L12 delete  -> E
(define (delete key al)
  (cond [(empty? al) empty]
        [(string=? (first (first al)) key) (rest al)]
        [else (cons (first al) (delete key (rest al)))]))
(define al (list (list "kai" 3) (list "lee" 8) (list "max" 5)))
(check-expect (delete "lee" al) (list (list "kai" 3) (list "max" 5)))
(check-expect (delete "zed" al) al)
(check-expect (delete "Kai" al) al)

;; MC7: only 6 9 3 7 4 builds the tree  -> B
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
(define (bst-add n bst)
  (cond [(empty? bst) (mk-node n empty empty)]
        [(= (get-label bst) n) bst]
        [(> (get-label bst) n)
         (mk-node (get-label bst) (bst-add n (get-left bst)) (get-right bst))]
        [else (mk-node (get-label bst) (get-left bst) (bst-add n (get-right bst)))]))
(define target (mk-node 6 (mk-node 3 empty (mk-node 4 empty empty))
                        (mk-node 9 (mk-node 7 empty empty) empty)))
(define (build order) (foldl bst-add empty order))
(check-expect (build (list 6 9 3 7 4)) target)
(check-expect (equal? (build (list 3 4 6 7 9)) target) false)
(check-expect (equal? (build (list 6 4 3 9 7)) target) false)
(check-expect (equal? (build (list 9 7 6 4 3)) target) false)
(check-expect (equal? (build (list 6 9 7 4 3)) target) false)

;; MC8: nt-add is applied 7 times  -> D
(define (nt-add nt)
  (cond [(number? nt) nt]
        [(empty? (rest nt)) (nt-add (first nt))]
        [else (+ (nt-add (first nt)) (nt-add (rest nt)))]))
(define (nt-add-apps nt)                  ; same recursion, counts applications
  (cond [(number? nt) 1]
        [(empty? (rest nt)) (add1 (nt-add-apps (first nt)))]
        [else (+ 1 (nt-add-apps (first nt)) (nt-add-apps (rest nt)))]))
(check-expect (nt-add (list 1 (list 2 3))) 6)
(check-expect (nt-add-apps (list 1 (list 2 3))) 7)

;; MC9: only C is linear and correct  -> C
;; A: local around the whole cond evaluates (mx (rest lst)) before the base case
(define (mx-A lst)
  (local [(define m (mx-A (rest lst)))]
    (cond [(empty? (rest lst)) (first lst)]
          [(> (first lst) m) (first lst)]
          [else m])))
(check-error (mx-A (list 5)))
;; C
(define (mx-C lst)
  (cond [(empty? (rest lst)) (first lst)]
        [else (local [(define m (mx-C (rest lst)))]
                (cond [(> (first lst) m) (first lst)]
                      [else m]))]))
(check-expect (mx-C (list 5)) 5)
(check-expect (mx-C (list 3 9 2)) 9)
(check-expect (mx-C (build-list 300 add1)) 300)      ; ascending: fast, so linear
;; B and D keep two recursive applications on the rest (still exponential)
(define (mx-B lst)
  (cond [(empty? (rest lst)) (first lst)]
        [(>= (first lst) (mx-B (rest lst))) (first lst)]
        [else (mx-B (rest lst))]))
(check-expect (mx-B (list 3 9 2)) 9)

;; MC10: a lambda is a value; its body is simplified only after it is applied  -> A
(check-expect ((lambda (x) (+ 1 2)) 'anything) 3)

;; MC11  -> E
(define (make-checker lo)
  (local [(define (ok? x) (and (>= x lo) (even? x)))]
    ok?))
(define p (make-checker 3))
(check-expect (filter p (list 1 2 4 5 6)) (list 4 6))
(check-expect (p 2) false)


;; MC12: my-compose: (Y -> Z) (X -> Y) -> (X -> Z)  -> C
;; g runs first (X -> Y), then f (Y -> Z)
(define (my-compose f g) (lambda (x) (f (g x))))
(check-expect ((my-compose length string->list) "hello") 5)       ; Str -> Nat
(check-expect ((my-compose add1 sqr) 3) 10)

;; MC13  -> B
(check-expect (foldr list empty (list 1 2 3)) (list 1 (list 2 (list 3 empty))))
(check-expect (foldl list empty (list 1 2 3)) (list 3 (list 2 (list 1 empty))))

;; MC14: only D is (list 2 4 6)  -> D
(check-expect (build-list 3 (lambda (i) (* 2 i))) (list 0 2 4))
(check-expect (filter even? (build-list 6 (lambda (i) i))) (list 0 2 4))
(check-expect (foldl (lambda (x y) (cons (* 2 x) y)) empty (list 1 2 3)) (list 6 4 2))
(check-expect (map (lambda (x) (* 2 x)) (build-list 3 add1)) (list 2 4 6))
(check-error (map + (list 1 2 3) (list 1 2)))

;; MC15: stable, and "A" < "a"  -> A
(check-expect (sort (list (list 1 "bee") (list 2 "Ant") (list 3 "ant") (list 4 "Ant"))
                    (lambda (p q) (string<? (second p) (second q))))
              (list (list 2 "Ant") (list 4 "Ant") (list 3 "ant") (list 1 "bee")))

;; MC16: (list 'A 'B 'D 'A) is the cycle  -> E   (valid-path? is defined in Q6 below)
(define g16 '((A (B)) (B (C D)) (C (E)) (D (A)) (E ())))
(define (cycle? lst g)
  (and (symbol=? (first lst) (first (reverse lst)))
       (cons? (rest lst))
       (valid-path? lst g)))

;; MC17  -> C
(define (sum-to n)
  (cond [(zero? n) 0]
        [else (+ n (sum-to (sub1 n)))]))
(check-expect (sum-to (sum-to 3)) 21)

;; MC18: without the second base case, merge reaches (first empty)  -> A
(define (merge-1base lst1 lst2)
  (cond [(empty? lst1) lst2]
        [(< (first lst1) (first lst2)) (cons (first lst1) (merge-1base (rest lst1) lst2))]
        [(> (first lst1) (first lst2)) (cons (first lst2) (merge-1base lst1 (rest lst2)))]
        [else (cons (first lst1) (cons (first lst2)
                                       (merge-1base (rest lst1) (rest lst2))))]))
(check-error (merge-1base (list 1 2) empty))
(check-expect (merge-1base empty empty) empty)

;; MC19  -> B
(define (middle-square-4 n)
  (quotient (remainder (sqr n) 1000000) 100))
(check-expect (sqr 1234) 1522756)
(check-expect (middle-square-4 1234) 5227)

;; MC20: the Nat that stores the list tape (list 1 0 1 1) (L23) -> D
(define (push value tape) (+ (* 2 tape) value))
(define (pop tape) (quotient tape 2))
(define (front tape) (remainder tape 2))
;; the first n Digits that front and pop read off a Nat tape
(define (read-tape t n)
  (cond [(zero? n) empty]
        [else (cons (front t) (read-tape (pop t) (sub1 n)))]))
(check-expect (read-tape 13 6) (list 1 0 1 1 0 0))        ; D
(check-expect (read-tape 11 4) (list 1 1 0 1))            ; A reads the digits the other way
(check-expect (foldr push 0 (list 1 0 1 1)) 13)           ; building it with push gives 13

;; MC21: the L04 subset is Turing complete (L23). MC22: alpha/beta (L22). Conceptual.

;; MC23: 19, applied 4 times  -> D
(define (digit-sum n)
  (cond [(< n 10) n]
        [else (+ (remainder n 10) (digit-sum (quotient n 10)))]))
(define (digit-sum-apps n)
  (cond [(< n 10) 1]
        [else (add1 (digit-sum-apps (quotient n 10)))]))
(check-expect (digit-sum 4096) 19)
(check-expect (digit-sum-apps 4096) 4)

;;
;; Q2  Stepping (final values)
;;
;; (a)
(define x 10)
(define (f y)
  (+ (local [(define x (* y 2))] (- x y)) x))
(check-expect (f 3) 13)
;; (b)
(define nums (list 1 2 3))
(check-expect (* (foldr + 0 nums) (length nums)) 18)
;; (c)  division by zero is reached; else is never reached
(define d 0)
(check-error (cond [(and (number? d) (> (/ 6 d) 1)) 'ok]
                   [else 'zero])
             "/: division by zero")

;;
;; Q3  Binary trees
;;
(define t9 (mk-node 'a (mk-node 'b (mk-node 'd empty empty) empty)
                    (mk-node 'c (mk-node 'e empty empty) (mk-node 'f empty empty))))
(define t9-nums (mk-node 1 (mk-node 2 (mk-node 3 empty empty) empty)
                         (mk-node 4 (mk-node 5 empty empty) (mk-node 6 empty empty))))

;; (a) same-shape?: BT BT -> Bool
(define (same-shape? t1 t2)
  (cond [(and (empty? t1) (empty? t2)) true]
        [(or (empty? t1) (empty? t2)) false]
        [else (and (same-shape? (get-left t1) (get-left t2))
                   (same-shape? (get-right t1) (get-right t2)))]))
(check-expect (same-shape? empty empty) true)
(check-expect (same-shape? empty t9) false)
(check-expect (same-shape? t9 empty) false)
(check-expect (same-shape? t9 t9-nums) true)
(check-expect (same-shape? (mk-node 1 (mk-node 2 empty empty) empty)
                           (mk-node 1 empty (mk-node 2 empty empty)))
              false)
(check-expect (same-shape? t9 (mk-node 'a (mk-node 'b empty (mk-node 'd empty empty))
                                       (get-right t9)))
              false)

;; (b) nodes-at-depth: Nat BT -> (listof Any)
;; (c)
(define (nodes-at-depth k bt)
  (cond [(empty? bt) empty]
        [(zero? k) (list (get-label bt))]
        [else (append (nodes-at-depth (sub1 k) (get-left bt))
                      (nodes-at-depth (sub1 k) (get-right bt)))]))
(check-expect (nodes-at-depth 0 t9) (list 'a))
(check-expect (nodes-at-depth 1 t9) (list 'b 'c))
(check-expect (nodes-at-depth 2 t9) (list 'd 'e 'f))
(check-expect (nodes-at-depth 5 t9) empty)
(check-expect (nodes-at-depth 0 empty) empty)

;;
;; Q4  General trees
;;
;; (a) nt-count: Num NTree -> Nat
(define (nt-count k nt)
  (cond [(number? nt) (cond [(= nt k) 1] [else 0])]
        [else (count/list k nt)]))
;; count/list: Num (listof NTree) -> Nat
(define (count/list k lont)
  (cond [(empty? lont) 0]
        [else (+ (nt-count k (first lont)) (count/list k (rest lont)))]))
(check-expect (nt-count 3 (list 3 (list 1 3) (list (list 3) 2))) 3)
(check-expect (nt-count 5 5) 1)
(check-expect (nt-count 5 4) 0)
(check-expect (nt-count 7 (list 1 (list 2))) 0)
;; (a) alternative with ALFs
(define (nt-count/alf k nt)
  (cond [(number? nt) (cond [(= nt k) 1] [else 0])]
        [else (foldr + 0 (map (lambda (sub) (nt-count/alf k sub)) nt))]))
(check-expect (nt-count/alf 3 (list 3 (list 1 3) (list (list 3) 2))) 3)
(check-expect (nt-count/alf 5 4) 0)
(check-expect (nt-count/alf 5 5) 1)

;; (b)
(define (eval exp)
  (cond [(number? exp) exp]
        [else (apply-exp (first exp) (rest exp))]))
(define (apply-exp op el)
  (cond [(empty? el) (cond [(symbol=? '+ op) 0]
                           [(symbol=? '* op) 1])]
        [(symbol=? '+ op) (+ (eval (first el)) (apply-exp op (rest el)))]
        [(symbol=? '* op) (* (eval (first el)) (apply-exp op (rest el)))]))
(check-expect (eval (list '* (list '+ 2 (list '*)) (list '+ (list '* 3 2) 1))) 21)

;; (c) remove-ones: AExp -> AExp
(define (remove-ones exp)
  (cond [(number? exp) exp]
        [else (cons (first exp) (remove/list (first exp) (rest exp)))]))
;; remove/list: (anyof '+ '*) (listof AExp) -> (listof AExp)
(define (remove/list op loe)
  (cond [(empty? loe) empty]
        [(and (symbol=? op '*) (number? (first loe)) (= (first loe) 1))
         (remove/list op (rest loe))]
        [else (cons (remove-ones (first loe)) (remove/list op (rest loe)))]))
(define r-eg (list '* 1 (list '+ 1 2) (list '* 1 1) 5))
(check-expect (remove-ones r-eg) (list '* (list '+ 1 2) (list '*) 5))
(check-expect (eval (remove-ones r-eg)) (eval r-eg))
(check-expect (remove-ones 1) 1)
(check-expect (remove-ones (list '+ 1 (list '* 2 1))) (list '+ 1 (list '* 2)))
(check-expect (remove-ones (list '*)) (list '*))

;;
;; Q5  Abstract list functions
;;
;; (a) all?: (X -> Bool) (listof X) -> Bool
(define (all? pred? lst)
  (foldr (lambda (x rsf) (and (pred? x) rsf)) true lst))
(check-expect (all? even? (list 2 4 6)) true)
(check-expect (all? even? (list 2 3 6)) false)
(check-expect (all? even? empty) true)

;; (b) histogram: (listof Nat) Nat -> (listof Nat)
(define (histogram lon k)
  (build-list k (lambda (i) (length (filter (lambda (x) (= x i)) lon)))))
(check-expect (histogram (list 1 3 1 0 1 7) 4) (list 1 3 0 1))
(check-expect (histogram empty 2) (list 0 0))
(check-expect (histogram (list 5 5) 0) empty)

;; (c) normalize: (listof Num) -> (listof Num)   Requires: non-empty, all positive
(define (normalize lon)
  (local [(define biggest (foldr max (first lon) lon))]
    (map (lambda (x) (/ x biggest)) lon)))
(check-expect (normalize (list 2 5 4)) (list 2/5 1 4/5))
(check-expect (normalize (list 7)) (list 1))
(check-expect (normalize (list 3 3)) (list 1 1))

;;
;; Q6  Directed graphs
;;
(define (neighbours v g)
  (cond [(empty? g) empty]
        [(symbol=? v (first (first g))) (second (first g))]
        [else (neighbours v (rest g))]))
(define (find-path orig dest g)
  (cond [(symbol=? orig dest) (list dest)]
        [else (local [(define nbrs (neighbours orig g))
                      (define path (find-path/list nbrs dest g))]
                (cond [(empty? path) empty]
                      [else (cons orig path)]))]))
(define (find-path/list nbrs dest g)
  (cond [(empty? nbrs) empty]
        [else (local [(define path (find-path (first nbrs) dest g))]
                (cond [(empty? path) (find-path/list (rest nbrs) dest g)]
                      [else path]))]))
(define g9 '((P (Q R)) (Q (S)) (R (T)) (S (U T)) (T ()) (U ())))
;; (a)
(check-expect (find-path 'P 'T g9) '(P Q S T))
(check-expect (find-path 'R 'T g9) '(R T))          ; the shorter route P R T exists
;; order of the nodes find-path is applied to, using the same recursion
(define (fp-trace orig dest g)
  (cond [(symbol=? orig dest) (list (list dest) (list orig))]
        [else (local [(define r (fpl-trace (neighbours orig g) dest g))]
                (list (cond [(empty? (first r)) empty]
                            [else (cons orig (first r))])
                      (cons orig (second r))))]))
(define (fpl-trace nbrs dest g)
  (cond [(empty? nbrs) (list empty empty)]
        [else (local [(define r (fp-trace (first nbrs) dest g))]
                (cond [(empty? (first r))
                       (local [(define r2 (fpl-trace (rest nbrs) dest g))]
                         (list (first r2) (append (second r) (second r2))))]
                      [else r]))]))
(check-expect (fp-trace 'P 'T g9) (list '(P Q S T) '(P Q S U T)))

;; (b) valid-path?: (listof Sym) Graph -> Bool
;; Requires: lst is non-empty and every symbol in lst is a node of g
(define (in? v los)
  (cond [(empty? los) false]
        [(symbol=? v (first los)) true]
        [else (in? v (rest los))]))
(define (valid-path? lst g)
  (cond [(empty? (rest lst)) true]
        [else (and (in? (second lst) (neighbours (first lst) g))
                   (valid-path? (rest lst) g))]))
(check-expect (valid-path? '(P Q S T) g9) true)
(check-expect (valid-path? '(P S T) g9) false)
(check-expect (valid-path? '(U) g9) true)
(check-expect (valid-path? '(P R T U) g9) false)
(check-expect (valid-path? '(T P) g9) false)
;; (b) alternative: membership with filter
(define (valid-path?/f lst g)
  (cond [(empty? (rest lst)) true]
        [else (and (cons? (filter (lambda (w) (symbol=? w (second lst)))
                                  (neighbours (first lst) g)))
                   (valid-path?/f (rest lst) g))]))
(check-expect (valid-path?/f '(P Q S T) g9) true)
(check-expect (valid-path?/f '(P S T) g9) false)

;; MC16 checks (need valid-path?)
(check-expect (cycle? (list 'A 'B 'C 'A) g16) false)
(check-expect (cycle? (list 'B 'C 'E 'B) g16) false)
(check-expect (cycle? (list 'A 'B 'D) g16) false)
(check-expect (cycle? (list 'D 'A 'D) g16) false)
(check-expect (cycle? (list 'A 'B 'D 'A) g16) true)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) dedupe-chars: Str -> Str
;; (b)
(define (dedupe-chars str)
  (local [;; seen?: Char (listof Char) -> Bool   (membership test; member? is not allowed)
          (define (seen? c loc)
            (cond [(empty? loc) false]
                  [(char=? c (first loc)) true]
                  [else (seen? c (rest loc))]))
          ;; dedupe/acc: (listof Char) (listof Char) -> (listof Char)
          ;; seen: the characters already kept
          (define (dedupe/acc loc seen)
            (cond [(empty? loc) empty]
                  [(seen? (first loc) seen) (dedupe/acc (rest loc) seen)]
                  [else (cons (first loc)
                              (dedupe/acc (rest loc) (cons (first loc) seen)))]))]
    (list->string (dedupe/acc (string->list str) empty))))
(check-expect (dedupe-chars "banana") "ban")
(check-expect (dedupe-chars "Mississippi") "Misp")
(check-expect (dedupe-chars "") "")
(check-expect (dedupe-chars "AaA") "Aa")
(check-expect (dedupe-chars "a b  b") "a b")
;; (b) alternative: membership with filter, result built in an accumulator and reversed once
(define (dedupe-chars/2 str)
  (local [(define (dedupe/acc loc kept)          ; kept: kept chars, newest first
            (cond [(empty? loc) (reverse kept)]
                  [(cons? (filter (lambda (k) (char=? k (first loc))) kept))
                   (dedupe/acc (rest loc) kept)]
                  [else (dedupe/acc (rest loc) (cons (first loc) kept))]))]
    (list->string (dedupe/acc (string->list str) empty))))
(check-expect (dedupe-chars/2 "Mississippi") "Misp")
(check-expect (dedupe-chars/2 "") "")

;;
;; Q8  Nat list + list
;;
;; (a) remove-at: (listof Nat) (listof Any) -> (listof Any)
;;     Requires: idxs is strictly increasing
;; (b)
(define (remove-at idxs lst)
  (local [;; rem/pos: (listof Nat) (listof Any) Nat -> (listof Any)
          ;; pos is the position of (first lst) in the original list
          (define (rem/pos idxs lst pos)
            (cond [(empty? lst) empty]
                  [(empty? idxs) lst]
                  [(= (first idxs) pos) (rem/pos (rest idxs) (rest lst) (add1 pos))]
                  [else (cons (first lst) (rem/pos idxs (rest lst) (add1 pos)))]))]
    (rem/pos idxs lst 0)))
(check-expect (remove-at (list 0 2 3) (list 'a 'b 'c 'd 'e)) (list 'b 'e))
(check-expect (remove-at empty (list 1 2)) (list 1 2))
(check-expect (remove-at (list 1 7) (list 'x 'y)) (list 'x))
(check-expect (remove-at (list 0) empty) empty)
(check-expect (remove-at (list 4) (list 1 2 3 4 5)) (list 1 2 3 4))

;;
;; Q9  Sorting and producing functions
;;
;; (a) top-k: Nat (listof Num) -> (listof Num)   Requires: k <= (length lon)
(define (top-k k lon)
  (local [(define sorted (sort lon >))]
    (map second
         (filter (lambda (p) (< (first p) k))
                 (map list (build-list (length sorted) (lambda (i) i)) sorted)))))
(check-expect (top-k 3 (list 5 1 9 3 9 7)) (list 9 9 7))
(check-expect (top-k 0 (list 4 2)) empty)
(check-expect (top-k 2 (list 4 2)) (list 4 2))
;; (a) alternative: foldl keeps the first k of the sorted list
(define (top-k/2 k lon)
  (reverse (foldl (lambda (x acc) (cond [(< (length acc) k) (cons x acc)] [else acc]))
                  empty
                  (sort lon >))))
(check-expect (top-k/2 3 (list 5 1 9 3 9 7)) (list 9 9 7))
(check-expect (top-k/2 0 (list 4 2)) empty)

;; (b)(i) curry2: (X Y -> Z) -> (X -> (Y -> Z))
(define (curry2 f) (lambda (x) (lambda (y) (f x y))))
(check-expect (((curry2 -) 10) 3) 7)
(check-expect (((curry2 list) 'a) 'b) (list 'a 'b))
;; (b)(ii) subtract-from: Num (listof Num) -> (listof Num)
(define (subtract-from n lst) (map ((curry2 -) n) lst))
(check-expect (subtract-from 10 (list 1 2 3)) (list 9 8 7))
(check-expect (subtract-from 0 empty) empty)
