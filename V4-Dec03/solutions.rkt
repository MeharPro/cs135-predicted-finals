#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 4 (write on Thu Dec 3)
;; Solution code
;; Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1C 2B 3E 4C 5B 6D 7B 8E 9A 10D 11A 12D 13C 14E 15A 16D 17B 18C 19E 20A 21B 22E 23A
;;

;; MC1: (* (+ a 3) (- a 1)) with a = 4 takes 5 steps:
;;   (* (+ 4 3) (- a 1)) => (* 7 (- a 1)) => (* 7 (- 4 1)) => (* 7 3) => 21
(define a 4)
(check-expect (* (+ a 3) (- a 1)) 21)

;; MC2: only the cond with no true question (and no else) is an error
(check-error (cond [(< 5 1) 'x] [(> 1 5) 'y]))
(check-expect (cond [(> 2 3) 'a] [(= 2 2) 'b]) 'b)
(check-expect (cond [(zero? 0) 'z] [(/ 1 0) 'w]) 'z)
(check-expect (cond [false (/ 1 0)] [else 0]) 0)
(check-expect (cond [(symbol? 4) 'sym] [(number? 4) 'num]) 'num)

;; MC3: only E does not produce a list
(check-expect (list? (rest (list 7))) true)
(check-expect (list? (cons empty empty)) true)
(check-expect (list? (first (list (list 1 2) 3))) true)
(check-expect (list? (second (list 'a (list 'b) 'c))) true)
(check-expect (first (rest (list (list 1) 2 (list 3)))) 2)
(check-expect (list? (first (rest (list (list 1) 2 (list 3))))) false)

;; MC4: smallest recurs in a question AND again in the answer -> exponential;
;; the worst case is a descending list (the question is true at every level)
(define (smallest lst)
  (cond [(empty? (rest lst)) (first lst)]
        [(< (smallest (rest lst)) (first lst)) (smallest (rest lst))]
        [else (first lst)]))
(check-expect (smallest (list 5 4 3 2 1)) 1)
(check-expect (smallest (list 1 2 3 4 5)) 1)
;; sm-calls: number of applications of smallest made by (smallest lst)
(define (sm-calls lst)
  (cond [(empty? (rest lst)) 1]
        [(< (smallest (rest lst)) (first lst)) (+ 1 (* 2 (sm-calls (rest lst))))]
        [else (+ 1 (sm-calls (rest lst)))]))
(check-expect (sm-calls (list 5 4 3 2 1)) 31)      ; 2^5 - 1: exponential
(check-expect (sm-calls (list 6 5 4 3 2 1)) 63)
(check-expect (sm-calls (list 1 2 3 4 5)) 5)       ; ascending: linear

;; MC5: lecture index (L09); past the end gives empty
(define (index n lst)
  (cond [(empty? lst) empty]
        [(zero? n) (first lst)]
        [else (index (sub1 n) (rest lst))]))
(check-expect (index 3 (list 'p 'q 'r)) empty)
(check-expect (index 2 (list 'p 'q 'r)) 'r)

;; MC6: L12 association-list add: deletes the old pair, puts the new one first
(define (delete key al)
  (cond [(empty? al) empty]
        [(string=? (first (first al)) key) (rest al)]
        [else (cons (first al) (delete key (rest al)))]))
(define (add key value al)
  (cons (list key value) (delete key al)))
(define stock (list (list "pen" 3) (list "ink" 0) (list "cap" 5)))
(check-expect (add "ink" 9 stock)
              (list (list "ink" 9) (list "pen" 3) (list "cap" 5)))

;; MC7: complete BST of 1..1023 vs the degenerate BST from adding 1, 2, ..., 1023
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
;; visits: number of nodes bst-contains? examines when searching for n
(define (visits n t)
  (cond [(empty? t) 0]
        [(= (get-label t) n) 1]
        [(> (get-label t) n) (add1 (visits n (get-left t)))]
        [else (add1 (visits n (get-right t)))]))
(define (build-complete lo hi)
  (cond [(> lo hi) empty]
        [else (local [(define mid (quotient (+ lo hi) 2))]
                (mk-node mid (build-complete lo (sub1 mid))
                         (build-complete (add1 mid) hi)))]))
(define labels (build-list 1023 add1))
(define complete-t (build-complete 1 1023))
(define degenerate-t (foldl bst-add empty labels))
(check-expect (foldr max 0 (map (lambda (n) (visits n complete-t)) labels)) 10)
(check-expect (foldr max 0 (map (lambda (n) (visits n degenerate-t)) labels)) 1023)

;; MC8: L15 eval / apply-exp
(define (eval exp)
  (cond [(number? exp) exp]
        [else (apply-exp (first exp) (rest exp))]))
(define (apply-exp op el)
  (cond [(empty? el) (cond [(symbol=? '+ op) 0]
                           [(symbol=? '* op) 1])]
        [(symbol=? '+ op) (+ (eval (first el)) (apply-exp op (rest el)))]
        [(symbol=? '* op) (* (eval (first el)) (apply-exp op (rest el)))]))
(check-expect (eval (list '+ 1 (list '* 2 3 (list '+ 1 1)) (list '* 4))) 17)

;; MC9: conceptual (L16: local helpers can't be tested with check-expect).
;;   A check-expect inside a local is rejected:
;;   "check-expect: found a test that is not at the top level"

;; MC10: a lambda parameter shadows the global constant x (answer D)
(define x 100)
(check-expect ((lambda (x) (+ x 1)) 5) 6)

;; MC11: a function that produces different functions by cond
(define (pick op)
  (cond [(symbol=? op 'double) (lambda (x) (* 2 x))]
        [(symbol=? op 'square) sqr]
        [else (lambda (x) x)]))
(check-expect (+ ((pick 'square) 3) ((pick 'triple) 4)) 13)

;; MC12: foldr: (X Y -> Y) Y (listof X) -> Y   (L19); conceptual

;; MC13: foldr vs foldl with an accumulator-dependent count
(check-expect (foldr (lambda (x rsf) (cond [(> x rsf) (add1 rsf)] [else rsf]))
                     0 (list 1 2 3 0))
              2)
(check-expect (foldl (lambda (x rsf) (cond [(> x rsf) (add1 rsf)] [else rsf]))
                     0 (list 1 2 3 0))
              3)

;; MC14: (build-list 0 f) never applies f
(check-expect (build-list 0 (lambda (i) (/ 1 i))) empty)
(check-expect (append (build-list 0 (lambda (i) (/ 1 i))) (build-list 2 add1))
              (list 1 2))

;; MC15: descending strings via a flipped comparator
(check-expect (sort (list "pear" "Fig" "apple" "fig") (lambda (a b) (string<? b a)))
              (list "pear" "fig" "apple" "Fig"))

;; MC16 and Q6 use the graph code below (see Q6)

;; MC17: count-up (L14) and two altered versions
(define (count-up low high)
  (cond [(> low high) empty]
        [else (cons low (count-up (add1 low) high))]))
(define (count-up= low high)
  (cond [(= low high) empty]
        [else (cons low (count-up= (add1 low) high))]))
(define (count-up>= low high)
  (cond [(>= low high) empty]
        [else (cons low (count-up>= (add1 low) high))]))
(check-expect (count-up 1 3) (list 1 2 3))
(check-expect (count-up 5 3) empty)
(check-expect (count-up= 1 3) (list 1 2))      ; so option B is false
(check-expect (count-up>= 1 3) (list 1 2))     ; so option E is false
;; (count-up= 5 3) never terminates: low = 5, 6, 7, ... never equals 3

;; MC18: conceptual (L14: 902 steps for 8, 2110 for 16, "around 5000" for 32)

;; MC19: random-move with (random 3): West (else branch) is never chosen
(define (random-move3 location)
  (local [(define move (random 3))
          (define x (first location))
          (define y (second location))]
    (cond [(zero? move) (list x (add1 y))]
          [(= 1 move) (list x (sub1 y))]
          [(= 2 move) (list (add1 x) y)]
          [else (list (sub1 x) y)])))
(define moves (build-list 500 (lambda (i) (random-move3 (list 0 0)))))
(check-expect (filter (lambda (p) (= (first p) -1)) moves) empty)

;; MC20-MC22: conceptual (L21, L22)

;; MC23: factorial with local is still linear; (fact 4) = 24
(define (fact n)
  (cond [(zero? n) 1]
        [else (local [(define r (fact (sub1 n)))]
                (* n r))]))
(check-expect (fact 4) 24)
(check-expect (fact 0) 1)

;;
;; Q2  Stepping (final values)
;;
(define (g x)
  (local [(define (h y) (* x y))]
    (h (+ x 1))))
(check-expect (g 4) 20)
;; (b) the value is the lambda (lambda (y) (+ (* 3 3) y)); applying it checks it
(check-expect (((lambda (x) (lambda (y) (+ (* x x) y))) (+ 1 2)) 1) 10)
(define n 7)
(check-expect (and (not (even? n)) (not (> n 10)) (< (remainder n 4) 2)) false)

;;
;; Q3  BST minimum
;;
;; A BST is one of * empty * (list Nat BST BST), with the BST ordering property
(define t3
  (mk-node 20
           (mk-node 8 empty (mk-node 12 (mk-node 10 empty empty) empty))
           (mk-node 31 (mk-node 25 empty empty) empty)))

;; (a) bst-min: BST -> (anyof Nat false)
;; (b)
(define (bst-min t)
  (cond [(empty? t) false]
        [(empty? (get-left t)) (get-label t)]
        [else (bst-min (get-left t))]))
(check-expect (bst-min t3) 8)
(check-expect (bst-min empty) false)
(check-expect (bst-min (mk-node 5 empty (mk-node 9 empty empty))) 5)

;; (c) bst-remove-min: BST -> BST
;; Requires: t is not empty
(define (bst-remove-min t)
  (cond [(empty? (get-left t)) (get-right t)]
        [else (mk-node (get-label t)
                       (bst-remove-min (get-left t))
                       (get-right t))]))
(check-expect (bst-remove-min t3)
              (mk-node 20
                       (mk-node 12 (mk-node 10 empty empty) empty)
                       (mk-node 31 (mk-node 25 empty empty) empty)))
(check-expect (bst-remove-min (mk-node 4 empty empty)) empty)
(check-expect (bst-remove-min (bst-remove-min t3))
              (mk-node 20
                       (mk-node 12 empty empty)
                       (mk-node 31 (mk-node 25 empty empty) empty)))

;;
;; Q4  General trees
;;
;; (a) nt-count-positive: NTree -> Nat
(define (nt-count-positive nt)
  (cond [(number? nt) (cond [(> nt 0) 1] [else 0])]
        [(empty? (rest nt)) (nt-count-positive (first nt))]
        [else (+ (nt-count-positive (first nt)) (nt-count-positive (rest nt)))]))
(check-expect (nt-count-positive (list 3 (list -1 0 4) (list (list 2 -5)) 7)) 4)
(check-expect (nt-count-positive -2) 0)
(check-expect (nt-count-positive 6) 1)
(check-expect (nt-count-positive (list 0)) 0)
;; (a) alternative with abstract list functions
(define (nt-count-positive/alf nt)
  (cond [(number? nt) (cond [(> nt 0) 1] [else 0])]
        [else (foldr + 0 (map nt-count-positive/alf nt))]))
(check-expect (nt-count-positive/alf (list 3 (list -1 0 4) (list (list 2 -5)) 7)) 4)
(check-expect (nt-count-positive/alf -2) 0)

;; A VExp is one of
;; * Num
;; * Sym                     ; a variable such as 'x (never '+ or '*)
;; * (cons (anyof '+ '*) (listof VExp))
(define ve (list '+ (list '* 'x 'x) (list '* 3 'y) 'x))

;; (b) value after x := 2, y := 5, and eval on ve itself is an error
(check-expect (eval (list '+ (list '* 2 2) (list '* 3 5) 2)) 21)
(check-error (eval ve))

;; (c) aexp-subst: Sym Num VExp -> VExp   (mutual recursion)
(define (aexp-subst var val exp)
  (cond [(number? exp) exp]
        [(symbol? exp) (cond [(symbol=? exp var) val]
                             [else exp])]
        [else (cons (first exp) (subst-list var val (rest exp)))]))
;; subst-list: Sym Num (listof VExp) -> (listof VExp)
(define (subst-list var val loe)
  (cond [(empty? loe) empty]
        [else (cons (aexp-subst var val (first loe))
                    (subst-list var val (rest loe)))]))
(check-expect (aexp-subst 'x 2 ve) (list '+ (list '* 2 2) (list '* 3 'y) 2))
(check-expect (aexp-subst 'z 9 'z) 9)
(check-expect (aexp-subst 'x 2 'y) 'y)
(check-expect (aexp-subst 'x 1 4) 4)
(check-expect (aexp-subst 'q 0 (list '*)) (list '*))
(check-expect (eval (aexp-subst 'y 5 (aexp-subst 'x 2 ve))) 21)

;;
;; Q5  Abstract list functions (no explicit recursion, no named helpers)
;;
;; (a)
(define (my-filter pred? lst)
  (foldr (lambda (x rsf) (cond [(pred? x) (cons x rsf)] [else rsf])) empty lst))
(check-expect (my-filter odd? (list 1 2 3 4 5)) (list 1 3 5))
(check-expect (my-filter odd? empty) empty)

;; (b) word-lengths: (listof Str) -> (listof Nat)
(define (word-lengths los)
  (map (lambda (w) (length (string->list w)))
       (filter (lambda (w) (not (string=? w ""))) los)))
(check-expect (word-lengths (list "fold" "" "map" "lambda" "")) (list 4 3 6))
(check-expect (word-lengths empty) empty)
(check-expect (word-lengths (list "")) empty)
;; (b) alternative: map first, then drop the zeros
(define (word-lengths/v2 los)
  (filter (lambda (k) (> k 0)) (map (lambda (w) (length (string->list w))) los)))
(check-expect (word-lengths/v2 (list "fold" "" "map" "lambda" "")) (list 4 3 6))

;; (c) count-above-average: (listof Num) -> Nat    Requires: lon is non-empty
(define (count-above-average lon)
  (local [(define avg (/ (foldr + 0 lon) (length lon)))]
    (length (filter (lambda (x) (> x avg)) lon))))
(check-expect (count-above-average (list 4 8 1 7)) 2)
(check-expect (count-above-average (list 3 3 3)) 0)
(check-expect (count-above-average (list -2 10)) 1)
(check-expect (count-above-average (list 5)) 0)

;;
;; Q6  Directed graphs with cycles (L20 seen-accumulator version)
;;
(define (neighbours v g)
  (cond [(empty? g) empty]
        [(symbol=? v (first (first g))) (second (first g))]
        [else (neighbours v (rest g))]))
;; in?: Sym (listof Sym) -> Bool
(define (in? v los)
  (cond [(empty? los) false]
        [else (or (symbol=? v (first los)) (in? v (rest los)))]))
(define (find-path/acc orig dest g seen)
  (cond [(symbol=? orig dest) (list dest)]
        [else (local [(define nbrs (neighbours orig g))
                      (define path (find-path/list nbrs dest g (cons orig seen)))]
                (cond [(empty? path) empty]
                      [else (cons orig path)]))]))
(define (find-path/list nbrs dest g seen)
  (cond [(empty? nbrs) empty]
        [(in? (first nbrs) seen) (find-path/list (rest nbrs) dest g seen)]
        [else (local [(define path (find-path/acc (first nbrs) dest g seen))]
                (cond [(empty? path) (find-path/list (rest nbrs) dest g seen)]
                      [else path]))]))
(define (find-path orig dest g)
  (find-path/acc orig dest g empty))

(define g4 '((A (B D)) (B (C)) (C (A E)) (D (E F)) (E (B)) (F ())))
;; (a)
(check-expect (find-path 'A 'F g4) '(A D F))
;; the first skip: inside (find-path/list '(A E) 'F g4 '(C B A)), A is in seen
(check-expect (in? 'A '(C B A)) true)
(check-expect (find-path/list '(A E) 'F g4 '(C B A)) empty)
(check-expect (find-path 'B 'A g4) '(B C A))
(check-expect (find-path 'F 'A g4) empty)
(check-expect (in? 'Q empty) false)

;; MC16 (DAG version of find-path gives the same answer on a DAG)
(define (find-path-dag orig dest g)
  (cond [(symbol=? orig dest) (list dest)]
        [else (local [(define nbrs (neighbours orig g))
                      (define path (find-path-dag/list nbrs dest g))]
                (cond [(empty? path) empty]
                      [else (cons orig path)]))]))
(define (find-path-dag/list nbrs dest g)
  (cond [(empty? nbrs) empty]
        [else (local [(define path (find-path-dag (first nbrs) dest g))]
                (cond [(empty? path) (find-path-dag/list (rest nbrs) dest g)]
                      [else path]))]))
(define g16 '((P (Q R S)) (Q ()) (R (T)) (S (T)) (T ())))
(check-expect (find-path-dag 'P 'T g16) '(P R T))
(check-expect (find-path 'P 'T g16) '(P R T))

;; (b) out-degrees: Graph -> (listof (list Sym Nat))
(define (out-degrees g)
  (map (lambda (entry) (list (first entry) (length (second entry)))) g))
(check-expect (out-degrees g4)
              (list (list 'A 2) (list 'B 1) (list 'C 2) (list 'D 2) (list 'E 1) (list 'F 0)))
(check-expect (out-degrees empty) empty)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) longest-run: Str -> Nat
;; (b)
(define (longest-run str)
  (local [;; run/acc: (listof Char) Char Nat Nat -> Nat
          ;; prev: char of the current run, cur: its length, best: longest finished run
          (define (run/acc loc prev cur best)
            (cond [(empty? loc) (max cur best)]
                  [(char=? (first loc) prev) (run/acc (rest loc) prev (add1 cur) best)]
                  [else (run/acc (rest loc) (first loc) 1 (max cur best))]))
          (define chars (string->list str))]
    (cond [(empty? chars) 0]
          [else (run/acc (rest chars) (first chars) 1 0)])))
(check-expect (longest-run "aabbbbcdd") 4)
(check-expect (longest-run "") 0)
(check-expect (longest-run "x") 1)
(check-expect (longest-run "abccc") 3)      ; longest run is last
(check-expect (longest-run "aaab") 3)       ; longest run is first
(check-expect (longest-run "abab") 1)
(check-expect (longest-run "  !!!  ") 3)

;;
;; Q8  Recursion on two lists
;;
;; (a) prefix?: (listof Num) (listof Num) -> Bool
;; (b)
(define (prefix? lst1 lst2)
  (cond [(empty? lst1) true]
        [(empty? lst2) false]
        [else (and (= (first lst1) (first lst2))
                   (prefix? (rest lst1) (rest lst2)))]))
(check-expect (prefix? (list 1 2) (list 1 2 3)) true)
(check-expect (prefix? (list 1 3) (list 1 2 3)) false)
(check-expect (prefix? empty (list 4 5)) true)
(check-expect (prefix? empty empty) true)
(check-expect (prefix? (list 1 2 3) (list 1 2)) false)
(check-expect (prefix? (list 7) empty) false)
(check-expect (prefix? (list 2 2) (list 2 2)) true)

;;
;; Q9  Sorting and producing functions
;;
;; A Player is a (list Str Nat Nat)    ; name, goals, assists
(define team (list (list "Ito" 3 4) (list "Ali" 5 1) (list "Bea" 2 5)
                   (list "Cho" 6 0) (list "Dev" 1 1)))
;; (a) leaderboard: (listof Player) -> (listof Player)
(define (leaderboard lop)
  (sort (sort lop (lambda (p q) (string<? (first p) (first q))))
        (lambda (p q) (> (+ (second p) (third p)) (+ (second q) (third q))))))
(check-expect (leaderboard team)
              (list (list "Bea" 2 5) (list "Ito" 3 4) (list "Ali" 5 1)
                    (list "Cho" 6 0) (list "Dev" 1 1)))
(check-expect (leaderboard empty) empty)
;; (a) alternative: one comparator
(define (leaderboard/v2 lop)
  (sort lop
        (lambda (p q)
          (local [(define tp (+ (second p) (third p)))
                  (define tq (+ (second q) (third q)))]
            (or (> tp tq)
                (and (= tp tq) (string<? (first p) (first q))))))))
(check-expect (leaderboard/v2 team) (leaderboard team))

;; (b) make-counter: (X -> Bool) -> ((listof X) -> Nat)
(define (make-counter pred?)
  (lambda (lst) (length (filter pred? lst))))
(check-expect ((make-counter even?) (list 1 2 4 7)) 2)
(check-expect ((make-counter even?) empty) 0)
(check-expect ((make-counter (lambda (s) (string<? s "m"))) (list "apple" "zoo" "kiwi")) 2)
(define count-negatives (make-counter (lambda (x) (< x 0))))
(check-expect (count-negatives (list -1 2 -3 0)) 2)
