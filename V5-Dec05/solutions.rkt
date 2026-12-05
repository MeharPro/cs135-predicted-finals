#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 5 (write on Sat Dec 5)
;; Solution code
;; Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1B 2D 3A 4E 5C 6B 7D 8A 9E 10C 11B 12E 13D 14A 15C 16E 17A 18B 19D 20C 21E 22A 23D
;;

;; MC1: first step of (g 3 4) replaces g by its lambda
(define (g x y) (- (* 2 x) y))
(check-expect (g 3 4) 2)
(check-expect ((lambda (x y) (- (* 2 x) y)) 3 4) 2)

;; MC2: (sin pi) is inexact and not exactly 0
(check-within (sin pi) 0 0.0001)                 ; answer D passes
(check-expect (= (sin pi) 0) false)              ; so option E fails
(check-expect (inexact? (sin pi)) true)
;; (check-expect (sin pi) 0) and (check-expect (sin pi) #i0.0) are rejected:
;;   "first argument of equality cannot be an inexact number" /
;;   "check-expect: cannot compare inexact numbers"  (checked separately)

;; MC3: quote notation
(check-expect '(1 (a b) () "c") (list 1 (list 'a 'b) empty "c"))
(check-expect (length '(1 (a b) () "c")) 4)
(check-expect (symbol? (first (list 'empty))) true)   ; 'empty is a symbol, not empty

;; MC4: insertion sort (L08); count the applications of insert
(define (insert n lst)
  (cond [(empty? lst) (cons n empty)]
        [(< n (first lst)) (cons n lst)]
        [else (cons (first lst) (insert n (rest lst)))]))
(define (isort lst)
  (cond [(empty? lst) empty]
        [else (insert (first lst) (isort (rest lst)))]))
;; insert-calls: number of insert applications made by (isort lst)
(define (insert-calls lst)
  (cond [(empty? lst) 0]
        [else (+ (insert-calls (rest lst))
                 (add1 (length (filter (lambda (y) (<= y (first lst)))
                                       (isort (rest lst))))))]))
(check-expect (isort (list 5 4 3 2 1)) (list 1 2 3 4 5))
(check-expect (insert-calls (list 5 4 3 2 1)) 15)   ; worst
(check-expect (insert-calls (list 1 2 3 4 5)) 5)
(check-expect (insert-calls (list 2 1 4 3 5)) 7)
(check-expect (insert-calls (list 1 3 5 2 4)) 8)
(check-expect (insert-calls (list 5 1 2 3 4)) 9)

;; MC5: first-n / rest-n (L09)
(define (first-n n lst)
  (cond [(or (empty? lst) (zero? n)) empty]
        [else (cons (first lst) (first-n (sub1 n) (rest lst)))]))
(define (rest-n n lst)
  (cond [(or (empty? lst) (zero? n)) lst]
        [else (rest-n (sub1 n) (rest lst))]))
(check-expect (rest-n 2 (first-n 2 (list 1 2 3 4 5))) empty)
(check-expect (first-n 4 (rest-n 2 (list 1 2 3 4 5))) (list 3 4 5))
(check-expect (first-n 2 (rest-n 2 (list 1 2 3 4 5))) (list 3 4))     ; answer C
(check-expect (first-n 3 (rest-n 3 (list 1 2 3 4 5))) (list 4 5))
(check-expect (rest-n 3 (list 1 2 3 4)) (list 4))

;; MC6: uppercase letters come before lowercase letters
(check-expect (sort (list #\b #\Z #\a #\Y) char<?) (list #\Y #\Z #\a #\b))
(check-expect (char<? #\Z #\a) true)

;; MC7: in-order listing of a BT
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
(define (in-order bt)
  (cond [(empty? bt) empty]
        [else (append (in-order (get-left bt))
                      (list (get-label bt))
                      (in-order (get-right bt)))]))
(define mc7-tree
  (mk-node 6 (mk-node 2 (mk-node 8 empty empty) empty)
           (mk-node 5 empty (mk-node 1 empty empty))))
(check-expect (in-order mc7-tree) (list 8 2 6 5 1))

;; MC8 and Q4(b): L18 alternative AExp (operators stored as functions)
(define (eval exp)
  (cond [(number? exp) exp]
        [else (apply-exp (first exp) (rest exp))]))
(define (apply-exp op args)
  (cond [(empty? args) (op)]
        [else (op (eval (first args))
                  (apply-exp op (rest args)))]))
(check-expect (+) 0)                 ; (op) with no arguments: why the contract
(check-expect (*) 1)                 ; (Num Num -> Num) is not quite right
(check-expect (apply-exp + empty) 0)

;; MC9: (define c (* 2 pi-ish 7)) outside the local is an error:
;;   "pi-ish: this variable is not defined"   (checked separately)
(define (area r)
  (local [(define pi-ish 22/7)]
    (* pi-ish r r)))
(check-expect (area 7) 154)

;; MC10: filter with lambda and and
(check-expect (filter (lambda (x) (and (even? x) (> x 4))) (list 2 6 3 8 4 10 7))
              (list 6 8 10))

;; MC11: make-adder produces a function
(define (make-adder n) (lambda (m) (+ n m)))
(check-expect ((make-adder 5) 2) 7)

;; MC12: build-list: Nat (Nat -> X) -> (listof X)
(check-expect (build-list 3 (lambda (i) (* 10 i))) (list 0 10 20))

;; MC13: foldl cons reverses the top level only
(check-expect (foldl cons (list 'z) (list 'a (list 'b 'c) 'd))
              (list 'd (list 'b 'c) 'a 'z))
(check-expect (foldr cons (list 'z) (list 'a (list 'b 'c) 'd))
              (list 'a (list 'b 'c) 'd 'z))

;; MC14: multi-list map with list
(check-expect (map list (list 'a 'b 'c) (build-list 3 add1))
              (list (list 'a 1) (list 'b 2) (list 'c 3)))

;; MC15: L18 merge with one predicate prefers the SECOND list on ties
(define (merge <? lst1 lst2)
  (cond [(empty? lst1) lst2]
        [(empty? lst2) lst1]
        [(<? (first lst1) (first lst2))
         (cons (first lst1) (merge <? (rest lst1) lst2))]
        [else (cons (first lst2) (merge <? lst1 (rest lst2)))]))
(check-expect (merge (lambda (a b) (< (second a) (second b)))
                     (list (list 'a 1) (list 'b 3))
                     (list (list 'c 1) (list 'd 2)))
              (list (list 'c 1) (list 'a 1) (list 'd 2) (list 'b 3)))

;; MC16: on cg the DAG version of find-path never terminates (P -> Q -> R fails,
;; then P -> Q -> R -> P ...). The seen version terminates with empty.
(define (neighbours v g)
  (cond [(empty? g) empty]
        [(symbol=? v (first (first g))) (second (first g))]
        [else (neighbours v (rest g))]))
(define (in? v los)
  (cond [(empty? los) false]
        [else (or (symbol=? v (first los)) (in? v (rest los)))]))
(define (find-path/acc orig dest g seen)
  (cond [(symbol=? orig dest) (list dest)]
        [else (local [(define nbrs (neighbours orig g))
                      (define path (find-path/seen-list nbrs dest g (cons orig seen)))]
                (cond [(empty? path) empty]
                      [else (cons orig path)]))]))
(define (find-path/seen-list nbrs dest g seen)
  (cond [(empty? nbrs) empty]
        [(in? (first nbrs) seen) (find-path/seen-list (rest nbrs) dest g seen)]
        [else (local [(define path (find-path/acc (first nbrs) dest g seen))]
                (cond [(empty? path) (find-path/seen-list (rest nbrs) dest g seen)]
                      [else path]))]))
(define cg '((P (Q)) (Q (R P)) (R ()) (S ())))
(check-expect (find-path/acc 'P 'S cg empty) empty)
(check-expect (find-path/acc 'P 'R cg empty) '(P Q R))
(check-expect (in? 'P empty) false)

;; MC17: only A follows the Rules for Recursion; all five do terminate on these inputs
(define (f17a n) (cond [(zero? n) 1] [else (* 2 (f17a (sub1 n)))]))
(check-expect (f17a 5) 32)
(define (f17b n) (cond [(zero? n) 1] [else (* 2 (f17b (quotient n 2)))]))
(define (f17c n) (cond [(zero? n) 0] [else (+ n (f17c (- n 2)))]))    ; loops on odd n
(define (f17d n m) (cond [(zero? m) n] [else (f17d m (remainder n m))]))
(define (f17e n lim) (cond [(> n lim) 0] [else (+ n (f17e (add1 n) lim))]))
(check-expect (f17b 5) 8)
(check-expect (f17c 4) 6)
(check-expect (f17d 100 85) 5)
(check-expect (f17e 1 3) 6)

;; MC18, MC20-MC22: conceptual (L14, L21, L22)

;; MC19: (random 0) is an error; the others are fine
(check-error (random 0))
(check-expect (random 1) 0)
(check-expect (<= 1 (+ 1 (random 2)) 2) true)

;; MC23: countdown (L08) takes 6n + 4 steps
(define (countdown n)
  (cond [(zero? n) empty]
        [else (cons n (countdown (sub1 n)))]))
(check-expect (countdown 3) (list 3 2 1))
(check-expect (+ 4 (* 6 100)) 604)

;;
;; Q2  Stepping (final values)
;;
(define (f n)
  (local [(define a (+ n 2))
          (define b (* a 3))]
    (- b n)))
(check-expect (f 4) 14)
(check-expect (rest (map (lambda (x) (+ x 1)) (list 5 (* 2 3)))) (list 7))
(define code 5)
(check-error (cond [(and (number? code) (> code 9)) 'big]
                   [(symbol=? code 'go) 'run]
                   [else 'wait]))

;;
;; Q3  Binary trees
;;
;; A BT is one of * empty * (list Nat BT BT)    (labels need not be ordered)
(define bt5
  (mk-node 4
           (mk-node 9 (mk-node 2 empty empty) (mk-node 7 empty empty))
           (mk-node 1 empty (mk-node 7 (mk-node 3 empty empty) empty))))

;; (a) label-path: Nat BT -> (listof Nat)
;; (b) linear: each subtree is searched at most once (L16.3 idea)
(define (label-path n bt)
  (cond [(empty? bt) empty]
        [(= (get-label bt) n) (list n)]
        [else
         (local [(define lpath (label-path n (get-left bt)))]
           (cond [(empty? lpath)
                  (local [(define rpath (label-path n (get-right bt)))]
                    (cond [(empty? rpath) empty]
                          [else (cons (get-label bt) rpath)]))]
                 [else (cons (get-label bt) lpath)]))]))
(check-expect (label-path 7 bt5) (list 4 9 7))       ; leftmost 7
(check-expect (label-path 3 bt5) (list 4 1 7 3))
(check-expect (label-path 4 bt5) (list 4))
(check-expect (label-path 8 bt5) empty)
(check-expect (label-path 8 empty) empty)

;; (c) count-leaves: BT -> Nat
(define (count-leaves bt)
  (cond [(empty? bt) 0]
        [(and (empty? (get-left bt)) (empty? (get-right bt))) 1]
        [else (+ (count-leaves (get-left bt)) (count-leaves (get-right bt)))]))
(check-expect (count-leaves bt5) 3)
(check-expect (count-leaves empty) 0)
(check-expect (count-leaves (mk-node 1 empty empty)) 1)
(check-expect (count-leaves (mk-node 1 (mk-node 2 empty empty) empty)) 1)

;;
;; Q4  General trees
;;
;; (a) nt-max: NTree -> Num
(define (nt-max nt)
  (cond [(number? nt) nt]
        [(empty? (rest nt)) (nt-max (first nt))]
        [else (max (nt-max (first nt)) (nt-max (rest nt)))]))
(check-expect (nt-max (list 3 (list 8 1) (list (list 6 8) 2))) 8)
(check-expect (nt-max (list -4 (list -9 -2) (list (list -7)))) -2)
(check-expect (nt-max 5) 5)
(check-expect (nt-max (list (list -1))) -1)
;; (a) alternative with abstract list functions (base from the first subtree, not 0)
(define (nt-max/alf nt)
  (cond [(number? nt) nt]
        [else (foldr max (nt-max/alf (first nt)) (map nt-max/alf (rest nt)))]))
(check-expect (nt-max/alf (list -4 (list -9 -2) (list (list -7)))) -2)
(check-expect (nt-max/alf (list 3 (list 8 1) (list (list 6 8) 2))) 8)

;; (b)
(check-expect (eval (list * (list + (list *) (list +) 4) (list + 2 (list * 3)))) 25)
(check-expect (eval (list + (list *) (list +) 4)) 5)
(check-expect (eval (list + 2 (list * 3))) 5)

;; (c) aexp-max-arity: AExp -> Nat     (L15 AExp with symbols '+ '*)
(define (aexp-max-arity exp)
  (cond [(number? exp) 0]
        [else (max (length (rest exp)) (args-max-arity (rest exp)))]))
;; args-max-arity: (listof AExp) -> Nat
(define (args-max-arity loe)
  (cond [(empty? loe) 0]
        [else (max (aexp-max-arity (first loe)) (args-max-arity (rest loe)))]))
(check-expect (aexp-max-arity (list '+ (list '* 2 3 4 5) 1 (list '+))) 4)
(check-expect (aexp-max-arity 7) 0)
(check-expect (aexp-max-arity (list '*)) 0)
(check-expect (aexp-max-arity (list '* (list '+ 1 2) (list '+ 3 4 5))) 3)
(check-expect (aexp-max-arity (list '+ 1 2 3 (list '* 4))) 4)

;;
;; Q5  Abstract list functions (no explicit recursion, no named helpers)
;;
;; (a)
(define (rev-negate lst)
  (foldl (lambda (x acc) (cons (- x) acc)) empty lst))
(check-expect (rev-negate (list 1 -2 3)) (list -3 2 -1))
(check-expect (rev-negate empty) empty)

;; A Matrix is a (listof (listof Num))
;; Requires: all rows have the same non-zero length
;; (b) scale-matrix: Num Matrix -> Matrix
(define (scale-matrix k m)
  (map (lambda (row) (map (lambda (x) (* k x)) row)) m))
(check-expect (scale-matrix 2 (list (list 1 2 3) (list 4 5 6)))
              (list (list 2 4 6) (list 8 10 12)))
(check-expect (scale-matrix 5 empty) empty)
(check-expect (scale-matrix 0 (list (list 7))) (list (list 0)))

;; (c) column-sums: Matrix -> (listof Num)    Requires: m is non-empty
(define (column-sums m)
  (foldr (lambda (row acc) (map + row acc)) (first m) (rest m)))
(check-expect (column-sums (list (list 1 2 3) (list 4 5 6) (list 10 20 30)))
              (list 15 27 39))
(check-expect (column-sums (list (list 4 -1))) (list 4 -1))
;; (c) alternative: start from a row of zeros
(define (column-sums/v2 m)
  (foldr (lambda (row acc) (map + row acc))
         (build-list (length (first m)) (lambda (i) 0))
         m))
(check-expect (column-sums/v2 (list (list 1 2 3) (list 4 5 6) (list 10 20 30)))
              (list 15 27 39))

;;
;; Q6  Directed graphs (DAG find-path from L20)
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
(define g5 '((S (A B)) (A (C D)) (B (T)) (C (E)) (D (T)) (E ()) (T ())))
;; (a)
(check-expect (find-path 'S 'T g5) '(S A D T))
(check-expect (find-path 'C 'T g5) empty)
(check-expect (find-path 'E 'T g5) empty)
(check-expect (find-path 'A 'T g5) '(A D T))

;; (b) sources: Graph -> (listof Sym)
(define (sources g)
  (local [(define targets (foldr append empty (map second g)))]
    (map first
         (filter (lambda (entry)
                   (empty? (filter (lambda (w) (symbol=? w (first entry))) targets)))
                 g))))
(check-expect (sources g5) '(S))
(check-expect (sources '((A (C)) (B (C D)) (C ()) (D ()))) '(A B))
(check-expect (sources '((A (B)) (B (A)))) empty)
(check-expect (sources empty) empty)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) palindrome?: Str -> Bool
;; (b)
(define (palindrome? str)
  (local [;; rev/acc: (listof Char) (listof Char) -> (listof Char)
          (define (rev/acc loc acc)
            (cond [(empty? loc) acc]
                  [else (rev/acc (rest loc) (cons (first loc) acc))]))
          (define letters (filter (lambda (c) (not (char=? c #\space)))
                                  (string->list str)))]
    (string=? (list->string letters) (list->string (rev/acc letters empty)))))
(check-expect (palindrome? "never odd or even") true)
(check-expect (palindrome? "step on no pets") true)
(check-expect (palindrome? "abca") false)
(check-expect (palindrome? "") true)
(check-expect (palindrome? "ab a") true)
(check-expect (palindrome? "Aa") false)
;; (b) alternative: the helper skips spaces itself and the wrapper compares the lists
(define (palindrome?/v2 str)
  (local [(define (rev/acc loc acc)
            (cond [(empty? loc) acc]
                  [(char=? (first loc) #\space) (rev/acc (rest loc) acc)]
                  [else (rev/acc (rest loc) (cons (first loc) acc))]))
          (define chars (string->list str))]
    (string=? (list->string (rev/acc (rev/acc chars empty) empty))
              (list->string (rev/acc chars empty)))))
(check-expect (palindrome?/v2 "never odd or even") true)
(check-expect (palindrome?/v2 "abca") false)
(check-expect (palindrome?/v2 "") true)

;;
;; Q8  Recursion on two lists (lockstep, leftovers kept)
;;
;; (a) pairwise-max: (listof Num) (listof Num) -> (listof Num)
;; (b)
(define (pairwise-max lon1 lon2)
  (cond [(empty? lon1) lon2]
        [(empty? lon2) lon1]
        [else (cons (max (first lon1) (first lon2))
                    (pairwise-max (rest lon1) (rest lon2)))]))
(check-expect (pairwise-max (list 3 9 2) (list 5 1 4 8 6)) (list 5 9 4 8 6))
(check-expect (pairwise-max (list 1 2) empty) (list 1 2))
(check-expect (pairwise-max empty (list -3)) (list -3))
(check-expect (pairwise-max (list -1 7 0) (list -2 7 1)) (list -1 7 1))

;;
;; Q9  Sorting and producing functions
;;
;; sym<?: Sym Sym -> Bool   (provided by the question; written here for testing)
(define (sym<? a b) (string<? (symbol->string a) (symbol->string b)))
(check-expect (sym<? 'date 'fig) true)
(check-expect (sym<? 'fig 'date) false)

;; A Count is a (list Sym Nat)
(define counts (list (list 'kiwi 2) (list 'fig 5) (list 'date 2)
                     (list 'apple 5) (list 'lime 1)))
;; (a) by-count: (listof Count) -> (listof Count)   (two stable passes)
(define (by-count loc)
  (sort (sort loc (lambda (p q) (sym<? (first p) (first q))))
        (lambda (p q) (> (second p) (second q)))))
(check-expect (by-count counts)
              (list (list 'apple 5) (list 'fig 5) (list 'date 2)
                    (list 'kiwi 2) (list 'lime 1)))
(check-expect (by-count empty) empty)
;; the wrong pass order sorts by name last:
(check-expect (sort (sort counts (lambda (p q) (> (second p) (second q))))
                    (lambda (p q) (sym<? (first p) (first q))))
              (list (list 'apple 5) (list 'date 2) (list 'fig 5)
                    (list 'kiwi 2) (list 'lime 1)))

;; (b) make-lookup: (listof (list Sym Num)) -> (Sym -> (anyof Num false))
(define (make-lookup al)
  (lambda (key)
    (local [(define matches (filter (lambda (pr) (symbol=? key (first pr))) al))]
      (cond [(empty? matches) false]
            [else (second (first matches))]))))
(define lookup-count (make-lookup counts))
(check-expect (lookup-count 'date) 2)
(check-expect (lookup-count 'pear) false)
(check-expect ((make-lookup empty) 'x) false)
(check-expect ((make-lookup (list (list 'tea 3) (list 'pie 5))) 'pie) 5)
;; (b) alternative with foldr
(define (make-lookup/v2 al)
  (lambda (key)
    (foldr (lambda (pr rsf) (cond [(symbol=? key (first pr)) (second pr)]
                                  [else rsf]))
           false al)))
(check-expect ((make-lookup/v2 counts) 'date) 2)
(check-expect ((make-lookup/v2 counts) 'pear) false)
