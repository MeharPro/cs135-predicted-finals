#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 2 (write on Sun Nov 29)
;; Solution code. Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1B 2E 3A 4C 5D 6E 7B 8D 9A 10C 11E 12A 13B 14D 15C 16E 17A 18B 19D 20C 21E 22A 23B
;;

;; MC1: the first step replaces only the leftmost constant (answer B)
(define a 4)
(define b 2)
(check-expect (* (- a b) (+ a 1)) 10)
(check-expect (* (- 4 b) (+ a 1)) 10)      ; B is the true first step

;; MC2: De Morgan. (not (and P Q)) = (or (not P) (not Q))  -> answer E
(define (mc2-orig x) (not (and (> x 0) (even? x))))
(define (mc2-a x) (and (not (> x 0)) (not (even? x))))
(define (mc2-b x) (or (> x 0) (even? x)))
(define (mc2-c x) (and (<= x 0) (odd? x)))
(define (mc2-d x) (not (or (> x 0) (even? x))))
(define (mc2-e x) (or (<= x 0) (odd? x)))
(define mc2-xs (list -3 -2 -1 0 1 2 3 4))
(check-expect (map mc2-e mc2-xs) (map mc2-orig mc2-xs))
(check-expect (list (mc2-orig 1) (mc2-a 1)) (list true false))   ; A differs at 1
(check-expect (list (mc2-orig 2) (mc2-b 2)) (list false true))   ; B differs at 2
(check-expect (list (mc2-orig 1) (mc2-c 1)) (list true false))   ; C differs at 1
(check-expect (list (mc2-orig 1) (mc2-d 1)) (list true false))   ; D differs at 1

;; MC3: cons adds ONE element in front -> 3 (answer A)
(check-expect (length (cons (list 1 2 3) (list (list 4 5) empty))) 3)

;; MC4: length is linear, called once per element -> quadratic (answer C)
(define (count-even-suffixes lst)
  (cond [(empty? lst) 0]
        [(even? (length lst)) (add1 (count-even-suffixes (rest lst)))]
        [else (count-even-suffixes (rest lst))]))
(check-expect (count-even-suffixes (list 'a 'b 'c 'd 'e)) 2)

;; MC5: appnd recurs only on lst0 (answer D)
(define (appnd lst0 lst1)
  (cond [(empty? lst0) lst1]
        [else (cons (first lst0) (appnd (rest lst0) lst1))]))
(check-expect (appnd (list 1 2) (list 'a)) (list 1 2 'a))

;; MC6 (answer E)
(check-expect (list->string (cons #\c (rest (string->list "bat")))) "cat")

;; MC7: only t2 satisfies the BST ordering property (answer B)
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
(define (leaf n) (mk-node n empty empty))
;; checker used only to confirm the MC answer
(define (bst-between? t lo hi)
  (cond [(empty? t) true]
        [else (and (< lo (get-label t)) (< (get-label t) hi)
                   (bst-between? (get-left t) lo (get-label t))
                   (bst-between? (get-right t) (get-label t) hi))]))
(define (bst? t) (bst-between? t -1 1000))
(define t1 (mk-node 5 (mk-node 3 empty (leaf 6)) (leaf 8)))
(define t2 (mk-node 5 (mk-node 3 (leaf 1) (leaf 4)) (mk-node 8 (leaf 7) empty)))
(define t3 (mk-node 5 (leaf 3) (mk-node 8 (leaf 4) empty)))
(define t4 (mk-node 5 (leaf 6) (leaf 8)))
(define t5 (mk-node 5 (leaf 3) (leaf 5)))
(check-expect (map bst? (list t1 t2 t3 t4 t5)) (list false true false false false))

;; MC8: (list 1 empty 2) is not an NTree (answer D)
(define (NTree? x)
  (cond [(number? x) true]
        [(not (cons? x)) false]
        [(empty? (rest x)) (NTree? (first x))]
        [else (and (NTree? (first x)) (NTree? (rest x)))]))
(check-expect (map NTree? (list 7 (list 1 (list 2 3)) (list (list (list 4)))
                                (list 1 empty 2) (list 3.5 -2)))
              (list true true true false true))

;; MC9: value check for swap (alpha-conversion shape is conceptual, answer A)
(define (swap p)
  (local [(define x (first p))
          (define y (second p))]
    (list y x)))
(check-expect (swap (list 1 2)) (list 2 1))

;; MC10 (answer C)
(check-expect (((lambda (x) (lambda (y) (- x y))) 10) 3) 7)

;; MC11 (answer E)
(define (my-compose f g) (lambda (x) (f (g x))))
(check-expect ((my-compose (my-compose sqr add1) (lambda (x) (* 2 x))) 3) 49)
(check-expect ((my-compose (lambda (x) (* 2 x)) (my-compose sqr add1)) 3) 32)   ; option A

;; MC12: filter: (X -> Bool) (listof X) -> (listof X)   (answer A, L19)
(check-expect (filter odd? (list 1 2 3)) (list 1 3))

;; MC13 (answer B)
(check-expect (foldr cons (list 9) (list 1 2 3)) (list 1 2 3 9))
(check-expect (foldl cons (list 9) (list 1 2 3)) (list 3 2 1 9))         ; option A

;; MC14 (answer D)
(check-expect (filter odd? (build-list 6 (lambda (i) (+ i 3)))) (list 3 5 7))

;; MC15: only C (wrong argument order) errors
(check-error (sort < (list 3 1 2)))
(check-expect (sort (list 3 1 2) <) (list 1 2 3))
(check-expect (sort (list "b" "a") string<?) (list "a" "b"))
(check-expect (sort empty >) empty)
(check-expect (sort (list (list 2 'x) (list 1 'y)) (lambda (p q) (< (first p) (first q))))
              (list (list 1 'y) (list 2 'x)))

;; MC16 (answer E)
(define (neighbours v g)
  (cond [(empty? g) empty]
        [(symbol=? v (first (first g))) (second (first g))]
        [else (neighbours v (rest g))]))
(define g16 '((P (Q R)) (Q (S)) (R ()) (S (P R))))
(check-expect (map (lambda (v) (neighbours v g16)) '(S T)) (list (list 'P 'R) empty))

;; MC17: euclid 18 48 -> 6 after 5 applications (answer A)
(define (euclid n m)
  (cond [(zero? m) n]
        [else (euclid m (remainder n m))]))
(check-expect (euclid 18 48) 6)
(define (euclid-calls n m)                 ; counts applications of euclid
  (cond [(zero? m) 1]
        [else (add1 (euclid-calls m (remainder n m)))]))
(check-expect (euclid-calls 18 48) 5)

;; MC18: conceptual (L14 slide 31), answer B

;; MC19: (random 1) is always 0 (answer D)
(check-expect (random 1) 0)

;; MC20 (answer C)
(define (middle-square-4 n)
  (quotient (remainder (sqr n) 1000000) 100))
(check-expect (middle-square-4 519) 2693)

;; MC21, MC22: conceptual (L22), answers E, A

;; MC23: sum-to is linear (answer B)
(define (sum-to n)
  (cond [(zero? n) 0]
        [else (+ n (sum-to (sub1 n)))]))
(check-expect (sum-to 4) 10)

;;
;; Q2  Stepping (final values)
;;
(define (f2a n)
  (local [(define (dbl x) (* 2 x))]
    (dbl (+ n 1))))
(check-expect (f2a 4) 10)
(check-expect ((lambda (f) (f 2)) (lambda (x) (* x x))) 4)
(define k 0)
(check-expect (or (= k 1) (zero? k) (> (/ 10 k) 2)) true)
(check-error (> (/ 10 k) 2))               ; the clause short-circuit avoids

;;
;; Q3  Binary search trees of Nat
;;
;; A BST is one of * empty * (list Nat BST BST), with the ordering property
(define bst-eg
  (mk-node 20
           (mk-node 10 (leaf 5) (mk-node 15 empty (leaf 17)))
           (mk-node 30 (leaf 25) empty)))
(check-expect bst-eg
              (list 20
                    (list 10 (list 5 empty empty)
                          (list 15 empty (list 17 empty empty)))
                    (list 30 (list 25 empty empty) empty)))

;; (a) bst-count-range: Nat Nat BST -> Nat
;; (b)
(define (bst-count-range lo hi t)
  (cond [(empty? t) 0]
        [(< (get-label t) lo) (bst-count-range lo hi (get-right t))]
        [(> (get-label t) hi) (bst-count-range lo hi (get-left t))]
        [else (+ 1
                 (bst-count-range lo hi (get-left t))
                 (bst-count-range lo hi (get-right t)))]))
(check-expect (bst-count-range 12 26 bst-eg) 4)
(check-expect (bst-count-range 31 40 bst-eg) 0)
(check-expect (bst-count-range 0 4 bst-eg) 0)
(check-expect (bst-count-range 17 17 bst-eg) 1)
(check-expect (bst-count-range 0 100 bst-eg) 7)
(check-expect (bst-count-range 1 2 empty) 0)

;; (c) bst->list: BST -> (listof Nat)
(define (bst->list t)
  (cond [(empty? t) empty]
        [else (append (bst->list (get-left t))
                      (cons (get-label t) (bst->list (get-right t))))]))
(check-expect (bst->list bst-eg) (list 5 10 15 17 20 25 30))
(check-expect (bst->list empty) empty)
(check-expect (bst->list (leaf 3)) (list 3))

;;
;; Q4  General trees
;;
;; An NTree is one of * Num * (cons NTree (listof NTree))
;; (a) nt-square: NTree -> NTree   (ALF version)
(define (nt-square nt)
  (cond [(number? nt) (sqr nt)]
        [else (map nt-square nt)]))
(check-expect (nt-square 5) 25)
(check-expect (nt-square (list 1 (list 2 -3) (list (list 4))))
              (list 1 (list 4 9) (list (list 16))))

;; (a) alternative: the L15 NTree template (number / one subtree / several)
(define (nt-square/t nt)
  (cond [(number? nt) (sqr nt)]
        [(empty? (rest nt)) (list (nt-square/t (first nt)))]
        [else (cons (nt-square/t (first nt)) (nt-square/t (rest nt)))]))
(check-expect (nt-square/t 5) 25)
(check-expect (nt-square/t (list 1 (list 2 -3) (list (list 4))))
              (list 1 (list 4 9) (list (list 16))))

;; An AExp is one of * Num * (cons (anyof '+ '*) (listof AExp))
(define (eval exp)
  (cond [(number? exp) exp]
        [else (apply-exp (first exp) (rest exp))]))
(define (apply-exp op el)
  (cond [(empty? el) (cond [(symbol=? '+ op) 0]
                           [(symbol=? '* op) 1])]
        [(symbol=? '+ op) (+ (eval (first el)) (apply-exp op (rest el)))]
        [(symbol=? '* op) (* (eval (first el)) (apply-exp op (rest el)))]))
;; (b)
(check-expect (eval (list '+ 3 (list '*) (list '* 2 (list '*) 5))) 14)
(check-expect (eval (list '*)) 1)

;; (c) aexp-numbers: AExp -> (listof Num)   (mutual recursion)
(define (aexp-numbers exp)
  (cond [(number? exp) (list exp)]
        [else (numbers/list (rest exp))]))
;; numbers/list: (listof AExp) -> (listof Num)
(define (numbers/list loe)
  (cond [(empty? loe) empty]
        [else (append (aexp-numbers (first loe)) (numbers/list (rest loe)))]))
(check-expect (aexp-numbers 7) (list 7))
(check-expect (aexp-numbers (list '+)) empty)
(check-expect (aexp-numbers (list '+ (list '* 4 2) 3 (list '+) (list '* 6)))
              (list 4 2 3 6))
(check-expect (aexp-numbers (list '* (list '+ (list '* 1 2) 3) 4)) (list 1 2 3 4))

;;
;; Q5  Abstract list functions (no explicit recursion, no named helpers)
;;
;; (a)
(define (my-map f lst)
  (foldr (lambda (x rsf) (cons (f x) rsf)) empty lst))
(check-expect (my-map add1 (list 1 2 3)) (list 2 3 4))
(check-expect (my-map sqr empty) empty)

;; (b) total-cost: (listof Num) (listof Nat) -> Num
;; Requires: both lists have the same length
(define (total-cost prices qtys)
  (foldr + 0 (map (lambda (p q) (cond [(>= q 10) (* (- p 1) q)]
                                      [else (* p q)]))
                  prices qtys)))
(check-expect (total-cost (list 3 5 2) (list 10 1 4)) 33)
(check-expect (total-cost empty empty) 0)
(check-expect (total-cost (list 4) (list 9)) 36)
(check-expect (total-cost (list 4) (list 12)) 36)

;; (c) squares-table: Nat -> (listof (list Nat Nat))
(define (squares-table n)
  (build-list n (lambda (i) (list (add1 i) (sqr (add1 i))))))
(check-expect (squares-table 4) (list (list 1 1) (list 2 4) (list 3 9) (list 4 16)))
(check-expect (squares-table 0) empty)
(check-expect (squares-table 1) (list (list 1 1)))

;;
;; Q6  Directed graphs
;;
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
(define g6 '((S (A B)) (A (C D)) (B (D)) (C ()) (D (T)) (T ())))
;; (a)
(check-expect (find-path 'S 'T g6) '(S A D T))
(check-expect (find-path 'A 'C g6) '(A C))
(check-expect (find-path 'C 'T g6) empty)
;; trace helper: the origins find-path is applied to, in order (B never appears)
(define (origins orig dest g)
  (cond [(symbol=? orig dest) (list orig)]
        [else (cons orig (origins/list (neighbours orig g) dest g))]))
(define (origins/list nbrs dest g)
  (cond [(empty? nbrs) empty]
        [else (local [(define path (find-path (first nbrs) dest g))]
                (cond [(empty? path) (append (origins (first nbrs) dest g)
                                             (origins/list (rest nbrs) dest g))]
                      [else (origins (first nbrs) dest g)]))]))
(check-expect (origins 'S 'T g6) '(S A C D T))

;; (b) remove-sinks: Graph -> Graph   (no explicit recursion)
(define (remove-sinks g)
  (local [(define sinks (map first (filter (lambda (e) (empty? (second e))) g)))
          (define (sink? v) (not (empty? (filter (lambda (s) (symbol=? s v)) sinks))))]
    (map (lambda (e) (list (first e) (filter (lambda (w) (not (sink? w))) (second e))))
         (filter (lambda (e) (not (empty? (second e)))) g))))
(check-expect (remove-sinks g6) '((S (A B)) (A (D)) (B (D)) (D ())))
(check-expect (remove-sinks '((X ()))) empty)
(check-expect (remove-sinks empty) empty)
(check-expect (remove-sinks '((A (B)) (B (A)))) '((A (B)) (B (A))))

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) squeeze: Str -> Str
;; (b)
(define (squeeze s)
  (local [;; squeeze/acc: (listof Char) Char -> (listof Char)
          ;; prev is the last character that was kept
          (define (squeeze/acc loc prev)
            (cond [(empty? loc) empty]
                  [(char=? (first loc) prev) (squeeze/acc (rest loc) prev)]
                  [else (cons (first loc) (squeeze/acc (rest loc) (first loc)))]))
          (define chars (string->list s))]
    (cond [(empty? chars) ""]
          [else (list->string
                 (cons (first chars) (squeeze/acc (rest chars) (first chars))))])))
(check-expect (squeeze "aaabccddd") "abcd")
(check-expect (squeeze "abba") "aba")
(check-expect (squeeze "") "")
(check-expect (squeeze "z") "z")
(check-expect (squeeze "  hi!!  ") " hi! ")

;; (b) alternative: result accumulator, reversed once in the wrapper
(define (squeeze/v2 s)
  (local [(define (sq/acc loc acc)        ; acc: kept chars, most recent first
            (cond [(empty? loc) acc]
                  [(and (cons? acc) (char=? (first loc) (first acc)))
                   (sq/acc (rest loc) acc)]
                  [else (sq/acc (rest loc) (cons (first loc) acc))]))]
    (list->string (reverse (sq/acc (string->list s) empty)))))
(check-expect (squeeze/v2 "aaabccddd") "abcd")
(check-expect (squeeze/v2 "abba") "aba")
(check-expect (squeeze/v2 "") "")

;;
;; Q8  Two lists
;;
;; (a) interleave: (listof Any) (listof Any) -> (listof Any)
;; (b)
(define (interleave lst1 lst2)
  (cond [(empty? lst1) lst2]
        [(empty? lst2) lst1]
        [else (cons (first lst1)
                    (cons (first lst2)
                          (interleave (rest lst1) (rest lst2))))]))
(check-expect (interleave (list 1 2 3) (list 'a 'b)) (list 1 'a 2 'b 3))
(check-expect (interleave empty (list 4 5)) (list 4 5))
(check-expect (interleave (list 4 5) empty) (list 4 5))
(check-expect (interleave (list "x") (list "y" "z" "w")) (list "x" "y" "z" "w"))
(check-expect (interleave empty empty) empty)

;; (b) alternative: swap the roles of the lists on every call
(define (interleave/v2 lst1 lst2)
  (cond [(empty? lst1) lst2]
        [else (cons (first lst1) (interleave/v2 lst2 (rest lst1)))]))
(check-expect (interleave/v2 (list 1 2 3) (list 'a 'b)) (list 1 'a 2 'b 3))
(check-expect (interleave/v2 empty (list 4 5)) (list 4 5))
(check-expect (interleave/v2 (list 4 5) empty) (list 4 5))
(check-expect (interleave/v2 (list "x") (list "y" "z" "w")) (list "x" "y" "z" "w"))

;;
;; Q9  Sorting and producing functions
;;
;; (a) sort-by-length: (listof Str) -> (listof Str)
(define (sort-by-length los)
  (local [(define (len s) (length (string->list s)))]
    (sort los (lambda (s1 s2) (or (< (len s1) (len s2))
                                  (and (= (len s1) (len s2))
                                       (string<? s1 s2)))))))
(check-expect (sort-by-length (list "pear" "fig" "kiwi" "apple" "date"))
              (list "fig" "date" "kiwi" "pear" "apple"))
(check-expect (sort-by-length empty) empty)
(check-expect (sort-by-length (list "bb" "a" "ab")) (list "a" "ab" "bb"))

;; (a) alternative: stable two-pass sort (secondary key first)
(define (sort-by-length/v2 los)
  (sort (sort los string<?)
        (lambda (s1 s2) (< (length (string->list s1)) (length (string->list s2))))))
(check-expect (sort-by-length/v2 (list "pear" "fig" "kiwi" "apple" "date"))
              (list "fig" "date" "kiwi" "pear" "apple"))

;; (b) make-between: Num Num -> (Num -> Bool)
(define (make-between x y)
  (lambda (n) (and (<= (min x y) n) (<= n (max x y)))))
(check-expect (filter (make-between 3 7) (list 1 3 5 8 7 10)) (list 3 5 7))
(check-expect (filter (make-between 7 3) (list 1 3 5 8 7 10)) (list 3 5 7))
(check-expect ((make-between 7 3) 5) true)
(check-expect ((make-between 0 0) 0) true)
(check-expect ((make-between -2 2) 3) false)
(check-expect ((make-between -2 2) -3) false)
