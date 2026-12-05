#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 8 (write on Fri Dec 11)
;; Solution code
;; Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1D 2C 3B 4C 5A 6B 7E 8A 9D 10A 11D 12B 13E 14B 15A 16C 17E 18B 19A 20E 21C 22D 23E
;;

;; MC1: 2d, x_0, long-name? and a.b=c are all valid identifiers (L02).
;; 135 is not: an identifier must contain at least one non-number.  -> D
(define 2d 1)
(define x_0 2)
(define long-name? 3)
(define a.b=c 4)
(check-expect (+ 2d x_0 long-name? a.b=c) 10)

;; MC2: only C is true  -> C
(check-expect (symbol? "apple") false)
(check-expect (number? (symbol? 7)) false)
(check-expect (boolean? (number? 'seven)) true)
(check-expect (symbol? (symbol=? 'a 'a)) false)
(check-expect (number? "42") false)

;; MC3: A Shipment is a (list Str Nat (listof Sym))  -> B
(define (nat? x) (and (number? x) (integer? x) (>= x 0)))
(define (shipment? x)
  (and (list? x) (= (length x) 3)
       (string? (first x))
       (nat? (second x))
       (list? (third x))
       (empty? (filter (lambda (s) (not (symbol? s))) (third x)))))
(check-expect (shipment? (list "Oslo" 3 'books)) false)
(check-expect (shipment? (list "Oslo" 0 empty)) true)
(check-expect (shipment? (list 'Oslo 3 (list 'books))) false)
(check-expect (shipment? (list "Oslo" 3/2 (list 'pens))) false)
(check-expect (shipment? (list "Oslo" (list 'pens) 3)) false)

;; MC4: sum-up-to applies index (linear) once per call -> quadratic  -> C
(define (index n lst)
  (cond [(empty? lst) empty]
        [(zero? n) (first lst)]
        [else (index (sub1 n) (rest lst))]))
(define (sum-up-to k lst)
  (cond [(zero? k) 0]
        [else (+ (index (sub1 k) lst) (sum-up-to (sub1 k) lst))]))
(check-expect (sum-up-to 4 (list 5 6 7 8)) 26)
;; count the applications of index made by sum-up-to on a list of length n:
;; 1 + 2 + ... + n = n(n+1)/2, a quadratic function of n
(define (index-apps n lst)
  (cond [(empty? lst) 1]
        [(zero? n) 1]
        [else (add1 (index-apps (sub1 n) (rest lst)))]))
(define (sum-up-to-apps k lst)
  (cond [(zero? k) 0]
        [else (+ (index-apps (sub1 k) lst) (sum-up-to-apps (sub1 k) lst))]))
(check-expect (sum-up-to-apps 10 (build-list 10 add1)) 55)
(check-expect (sum-up-to-apps 20 (build-list 20 add1)) 210)

;; MC5: appnd recurs only on lst0  -> A
(define (appnd lst0 lst1)
  (cond [(empty? lst0) lst1]
        [else (cons (first lst0) (appnd (rest lst0) lst1))]))
(define (appnd-apps lst0 lst1)
  (cond [(empty? lst0) 1]
        [else (add1 (appnd-apps (rest lst0) lst1))]))
(check-expect (appnd (list 1 2) (list 3)) (list 1 2 3))
(check-expect (appnd-apps (list 1 2 3) empty) (appnd-apps (list 1 2 3) (build-list 50 add1)))
(check-expect (appnd-apps (list 1 2 3) empty) 4)

;; MC6: only B is strictly increasing under string<?  -> B
(define (increasing? los)
  (cond [(or (empty? los) (empty? (rest los))) true]
        [else (and (string<? (first los) (second los)) (increasing? (rest los)))]))
(check-expect (increasing? (list "ca" "Car" "card" "cat")) false)
(check-expect (increasing? (list "Car" "Cat" "ca" "card")) true)
(check-expect (increasing? (list "Car" "ca" "Cat" "card")) false)
(check-expect (increasing? (list "Cat" "Car" "ca" "card")) false)
(check-expect (increasing? (list "Car" "Cat" "card" "ca")) false)

;; MC7: nodes whose label is examined: bst-contains? 3, bt-contains? 6  -> E
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
(define t7 (mk-node 8 (mk-node 4 (mk-node 2 empty empty) (mk-node 6 empty empty))
                    (mk-node 12 (mk-node 10 empty empty) (mk-node 14 empty empty))))
(define (bst-contains? n bst)
  (cond [(empty? bst) false]
        [(= (get-label bst) n) true]
        [(> (get-label bst) n) (bst-contains? n (get-left bst))]
        [else (bst-contains? n (get-right bst))]))
(define (bt-contains? label bt)
  (cond [(empty? bt) false]
        [(= (get-label bt) label) true]
        [else (or (bt-contains? label (get-left bt))
                  (bt-contains? label (get-right bt)))]))
(check-expect (bst-contains? 10 t7) true)
(check-expect (bt-contains? 10 t7) true)
;; same recursion, but produce (list found? nodes-examined)
(define (bst-visits n bst)
  (cond [(empty? bst) (list false 0)]
        [(= (get-label bst) n) (list true 1)]
        [else (local [(define r (cond [(> (get-label bst) n) (bst-visits n (get-left bst))]
                                      [else (bst-visits n (get-right bst))]))]
                (list (first r) (add1 (second r))))]))
(define (bt-visits label bt)
  (cond [(empty? bt) (list false 0)]
        [(= (get-label bt) label) (list true 1)]
        [else (local [(define l (bt-visits label (get-left bt)))]
                (cond [(first l) (list true (+ 1 (second l)))]
                      [else (local [(define r (bt-visits label (get-right bt)))]
                              (list (first r) (+ 1 (second l) (second r))))]))]))
(check-expect (bst-visits 10 t7) (list true 3))
(check-expect (bt-visits 10 t7) (list true 6))

;; MC8  -> A
(check-expect '((1 a) () (b (2))) (list (list 1 'a) empty (list 'b (list 2))))
(check-expect (equal? '((1 a) () (b (2))) (list (list 1 'a) (list empty) (list 'b (list 2)))) false)
(check-expect (equal? '((1 a) () (b (2))) (list (list 1 'a) empty (list 'b 2))) false)
(check-expect (equal? '((1 a) () (b (2))) (list (list '1 'a) 'empty (list 'b (list 2)))) false)

;; MC9  -> D (48)
(define a 1)
(define (f9 a)
  (local [(define b (+ a 10))
          (define (g a) (local [(define b (* a 2))] (+ a b)))]
    (+ b (g b))))
(check-expect (f9 2) 48)

;; MC10  -> A
(check-expect (map (lambda (f x) (f x)) (list add1 sqr even?) (list 1 2 3))
              (list 2 4 false))

;; MC11: only D produces an error  -> D
(define (make-adder n) (lambda (m) (+ n m)))
(check-expect ((make-adder 1) 2) 3)
(check-expect ((make-adder ((make-adder 1) 2)) 3) 6)
(check-expect (local [(define h (make-adder (make-adder 1)))] 'no-error) 'no-error)
(check-error ((make-adder (make-adder 1)) 2))
(check-expect (map (make-adder 3) (list 1 2)) (list 4 5))

;; MC12: sort: (listof X) (X X -> Bool) -> (listof X)  -> B
(define recs (list (list 'a 2) (list 'b 1)))
(check-expect (sort recs (lambda (p q) (< (second p) (second q))))
              (list (list 'b 1) (list 'a 2)))
(check-error (sort (lambda (p q) (< (second p) (second q))) recs))
(check-error (sort recs <))

;; MC13  -> E
(check-expect (foldl append empty (list (list 1 2) (list 3) (list 4 5)))
              (list 4 5 3 1 2))

;; MC14  -> B
(define table (list (list 'a 1 2) (list 'b 3 4) (list 'c 5 6)))
(check-expect (map first (map rest table)) (list 1 3 5))

;; MC15: make-sort: (X X -> Bool) -> ((listof X) -> (listof X))  -> A
(define (first-n n lst)
  (cond [(or (empty? lst) (zero? n)) empty]
        [else (cons (first lst) (first-n (sub1 n) (rest lst)))]))
(define (rest-n n lst)
  (cond [(or (empty? lst) (zero? n)) lst]
        [else (rest-n (sub1 n) (rest lst))]))
(define (split lst)
  (local [(define n (quotient (length lst) 2))]
    (list (first-n n lst) (rest-n n lst))))
(define (merge-by <? lst1 lst2)
  (cond [(empty? lst1) lst2]
        [(empty? lst2) lst1]
        [(<? (first lst1) (first lst2)) (cons (first lst1) (merge-by <? (rest lst1) lst2))]
        [else (cons (first lst2) (merge-by <? lst1 (rest lst2)))]))
(define (make-sort <?)
  (local [(define (mergesort lst)
            (cond [(or (empty? lst) (empty? (rest lst))) lst]
                  [else (local [(define s (split lst))]
                          (merge-by <? (mergesort (second s)) (mergesort (first s))))]))]
    mergesort))
(define sort-by-second (make-sort (lambda (x y) (< (second x) (second y)))))
(check-expect (sort-by-second (list (list 'a 3) (list 'b 1) (list 'c 3)))
              (list (list 'b 1) (list 'a 3) (list 'c 3)))

;; MC17: euclid's (f m (remainder n m)) is generative  -> E
(define (euclid n m) (cond [(zero? m) n] [else (euclid m (remainder n m))]))
(check-expect (euclid 100 85) 5)

;; MC19: (* 2 (random 3)) is one of 0, 2, 4  -> A
(define rolls (build-list 300 (lambda (i) (* 2 (random 3)))))
(check-expect (filter (lambda (r) (not (or (= r 0) (= r 2) (= r 4)))) rolls) empty)
(check-expect (and (cons? (filter zero? rolls))
                   (cons? (filter (lambda (r) (= r 2)) rolls))
                   (cons? (filter (lambda (r) (= r 4)) rolls)))
              true)

;; MC20: a cond machine on Nat tapes (L23) -> E
(define (push value tape) (+ (* 2 tape) value))
(define (pop tape) (quotient tape 2))
(define (front tape) (remainder tape 2))
(define (m state left head right steps)
  (cond
    [(symbol=? state 'halt) steps]
    [(and (symbol=? state 'A) (= head 0))
     (m 'B (push 1 left) (front right) (pop right) (add1 steps))]
    [(and (symbol=? state 'A) (= head 1))
     (m 'halt (push 0 left) (front right) (pop right) (add1 steps))]
    [(and (symbol=? state 'B) (= head 0))
     (m 'A (pop left) (front left) (push 1 right) (add1 steps))]))
(define (run machine) (machine 'A 0 0 0 0))
(check-expect (run m) 3)                                  ; E
(check-expect (m 'A 0 0 0 0) 3)
;; B is BB(2) from L23, which takes 6 steps:
(define (bb2 state left head right steps)
  (cond
    [(symbol=? state 'halt) steps]
    [(and (symbol=? state 'A) (= head 0))
     (bb2 'B (push 1 left) (front right) (pop right) (add1 steps))]
    [(and (symbol=? state 'A) (= head 1))
     (bb2 'B (pop left) (front left) (push 1 right) (add1 steps))]
    [(and (symbol=? state 'B) (= head 0))
     (bb2 'A (pop left) (front left) (push 1 right) (add1 steps))]
    [(and (symbol=? state 'B) (= head 1))
     (bb2 'halt (push 1 left) (front right) (pop right) (add1 steps))]))
(check-expect (run bb2) 6)

;; MC21: history (L22). MC22: busy beavers (L23). Conceptual.

;; MC23: value 32, linear in n  -> E
(define (pow b n)
  (cond [(zero? n) 1]
        [else (* b (pow b (sub1 n)))]))
(check-expect (pow 2 5) 32)
(define (pow-apps b n) (cond [(zero? n) 1] [else (add1 (pow-apps b (sub1 n)))]))
(check-expect (pow-apps 2 5) 6)
(check-expect (pow-apps 2 100) 101)

;;
;; Q2  Stepping (final values)
;;
;; (a)
(define (f n)
  (local [(define m (* 2 n))]
    (cond [(> m 10) m]
          [else (f (add1 m))])))
(check-expect (f 1) 14)
(check-expect (f 6) 12)
;; (b)
(check-expect ((lambda (g x) (g (g x))) add1 5) 7)
;; (c)
(define k 6)
(check-expect (cond [(< k 5) 'small]
                    [(and (> k 5) (odd? k)) 'odd-big]
                    [else (- k 2)])
              4)

;;
;; Q3  Binary trees and BSTs
;;
(define good (mk-node 10 (mk-node 5 (mk-node 2 empty empty) (mk-node 7 empty empty))
                      (mk-node 15 empty empty)))
(define sneaky (mk-node 10 (mk-node 5 (mk-node 2 empty empty) (mk-node 12 empty empty))
                        (mk-node 15 empty empty)))

;; (a) valid-between?: BT Int (anyof Nat false) -> Bool
;; (b) bst-valid?: BT -> Bool
(define (bst-valid? bt)
  (local [;; valid-between?: BT Int (anyof Nat false) -> Bool
          ;; are all labels of t > lo and (when hi is a number) < hi?
          (define (valid-between? t lo hi)
            (cond [(empty? t) true]
                  [(<= (get-label t) lo) false]
                  [(and (number? hi) (>= (get-label t) hi)) false]
                  [else (and (valid-between? (get-left t) lo (get-label t))
                             (valid-between? (get-right t) (get-label t) hi))]))]
    (valid-between? bt -1 false)))
(check-expect (bst-valid? empty) true)
(check-expect (bst-valid? (mk-node 0 empty empty)) true)
(check-expect (bst-valid? good) true)
(check-expect (bst-valid? sneaky) false)                       ; deep violation
(check-expect (bst-valid? (mk-node 4 (mk-node 6 empty empty) empty)) false)  ; local, left
(check-expect (bst-valid? (mk-node 4 empty (mk-node 3 empty empty))) false)  ; local, right
(check-expect (bst-valid? (mk-node 4 (mk-node 4 empty empty) empty)) false)  ; duplicate
(check-expect (bst-valid? (mk-node 10 empty (mk-node 20 (mk-node 9 empty empty) empty)))
              false)                                           ; deep, right side
(check-expect (bst-valid? (mk-node 10 empty (mk-node 20 (mk-node 11 empty empty) empty)))
              true)

;; (c) list->bst: (listof Nat) -> BST
(define (bst-add n bst)
  (cond [(empty? bst) (mk-node n empty empty)]
        [(= (get-label bst) n) bst]
        [(> (get-label bst) n)
         (mk-node (get-label bst) (bst-add n (get-left bst)) (get-right bst))]
        [else (mk-node (get-label bst) (get-left bst) (bst-add n (get-right bst)))]))
(define (list->bst lst) (foldl bst-add empty lst))
(check-expect (list->bst (list 5 2 8 6))
              (mk-node 5 (mk-node 2 empty empty) (mk-node 8 (mk-node 6 empty empty) empty)))
(check-expect (list->bst empty) empty)
(check-expect (bst-valid? (list->bst (list 9 3 14 1 7 12 20 5))) true)
;; foldr would add the LAST element first (wrong root):
(check-expect (get-label (foldr bst-add empty (list 5 2 8 6))) 6)

;;
;; Q4  General trees
;;
;; An NTree is one of * Num * (cons NTree (listof NTree))
;; (a) nt-leaves: NTree -> (listof Num)
(define (nt-leaves nt)
  (cond [(number? nt) (list nt)]
        [else (leaves/list nt)]))
;; leaves/list: (listof NTree) -> (listof Num)
(define (leaves/list lont)
  (cond [(empty? lont) empty]
        [else (append (nt-leaves (first lont)) (leaves/list (rest lont)))]))
(check-expect (nt-leaves 7) (list 7))
(check-expect (nt-leaves (list (list 3 (list 1)) 4 (list (list 1 5) 9)))
              (list 3 1 4 1 5 9))
(check-expect (nt-leaves (list (list (list 2)))) (list 2))
;; (a) alternative with ALFs
(define (nt-leaves/alf nt)
  (cond [(number? nt) (list nt)]
        [else (foldr append empty (map nt-leaves/alf nt))]))
(check-expect (nt-leaves/alf (list (list 3 (list 1)) 4 (list (list 1 5) 9)))
              (list 3 1 4 1 5 9))
(check-expect (nt-leaves/alf 7) (list 7))
;; (a) alternative: the L15 three-case template
(define (nt-leaves/3 nt)
  (cond [(number? nt) (list nt)]
        [(empty? (rest nt)) (nt-leaves/3 (first nt))]
        [else (append (nt-leaves/3 (first nt)) (nt-leaves/3 (rest nt)))]))
(check-expect (nt-leaves/3 (list (list 3 (list 1)) 4 (list (list 1 5) 9)))
              (list 3 1 4 1 5 9))
(check-expect (nt-leaves/3 7) (list 7))

;; (b)
(define (atom? x) (not (list? x)))
(define (flatten lst)
  (cond [(empty? lst) lst]
        [(atom? (first lst)) (cons (first lst) (flatten (rest lst)))]
        [else (append (flatten (first lst)) (flatten (rest lst)))]))
(check-expect (atom? empty) false)
(check-expect (flatten (list (list empty 'x) "yz" (list (list 3 empty)) true))
              (list 'x "yz" 3 true))

;; (c) sum-numbers: (listof Any) -> Num
(define (sum-numbers lst)
  (cond [(empty? lst) 0]
        [else (+ (sum-elem (first lst)) (sum-numbers (rest lst)))]))
;; sum-elem: Any -> Num
(define (sum-elem x)
  (cond [(list? x) (sum-numbers x)]
        [(number? x) x]
        [else 0]))
(check-expect (sum-numbers empty) 0)
(check-expect (sum-numbers (list 1 'a (list 2 "3" empty (list (list 4))) true)) 7)
(check-expect (sum-numbers (list 'p true #\q "9")) 0)
(check-expect (sum-numbers (list (list -1.5) 2)) 0.5)

;;
;; Q5  Abstract list functions
;;
;; (a) max-by: (X -> Num) (listof X) -> X    Requires: lst non-empty
(define (max-by key lst)
  (foldr (lambda (x best) (cond [(>= (key x) (key best)) x]
                                [else best]))
         (first lst) lst))
(check-expect (max-by abs (list 3 -7 2 7 -1)) -7)
(check-expect (max-by second (list (list 'a 2) (list 'b 5) (list 'c 5))) (list 'b 5))
(check-expect (max-by abs (list -4 4)) -4)
(check-expect (max-by abs (list 1 2 3)) 3)
(check-expect (max-by abs (list 9)) 9)

;; (b) index-pairs: (listof Any) -> (listof (list Nat Any))
(define (index-pairs lst)
  (map list (build-list (length lst) (lambda (i) i)) lst))
(check-expect (index-pairs (list 'a 'b 'c)) (list (list 0 'a) (list 1 'b) (list 2 'c)))
(check-expect (index-pairs empty) empty)

;; (c) sum-of-evens: (listof (listof Int)) -> (listof Int)
(define (sum-of-evens lol)
  (map (lambda (row) (foldr + 0 (filter even? row))) lol))
(check-expect (sum-of-evens (list (list 1 2 3 4) empty (list -2 5 6)))
              (list 6 0 4))
(check-expect (sum-of-evens empty) empty)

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
(define g8 '((S (A B)) (A (C D)) (B (T)) (C ()) (D (C)) (T ())))
;; (a)
(check-expect (find-path 'S 'T g8) '(S B T))
;; the order in which find-path is applied (as orig): same recursion, also collecting visits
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
(check-expect (fp-trace 'S 'T g8) (list '(S B T) '(S A C D C B T)))

;; (b) add-edge: Sym Sym Graph -> Graph
(define (add-edge u v g)
  (map (lambda (entry)
         (cond [(and (symbol=? (first entry) u)
                     (empty? (filter (lambda (w) (symbol=? w v)) (second entry))))
                (list u (append (second entry) (list v)))]
               [else entry]))
       g))
(check-expect (add-edge 'C 'T g8) '((S (A B)) (A (C D)) (B (T)) (C (T)) (D (C)) (T ())))
(check-expect (add-edge 'S 'T g8) '((S (A B T)) (A (C D)) (B (T)) (C ()) (D (C)) (T ())))
(check-expect (add-edge 'S 'B g8) g8)
(check-expect (find-path 'S 'T (add-edge 'C 'T g8)) '(S A C T))
;; (b) alternative with explicit recursion and an in? helper
(define (in? x los)
  (cond [(empty? los) false]
        [(symbol=? x (first los)) true]
        [else (in? x (rest los))]))
(define (add-edge/rec u v g)
  (cond [(empty? g) empty]
        [(symbol=? (first (first g)) u)
         (cons (cond [(in? v (second (first g))) (first g)]
                     [else (list u (append (second (first g)) (list v)))])
               (rest g))]
        [else (cons (first g) (add-edge/rec u v (rest g)))]))
(check-expect (add-edge/rec 'C 'T g8) (add-edge 'C 'T g8))
(check-expect (add-edge/rec 'S 'B g8) g8)
(check-expect (add-edge/rec 'S 'T g8) (add-edge 'S 'T g8))
(check-expect (add-edge/rec 'Q 'T empty) empty)
(check-expect (in? 'Z '(A B)) false)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) split-on: Char Str -> (listof Str)
;; (b)
(define (split-on c str)
  (local [;; split/acc: (listof Char) (listof Char) -> (listof Str)
          ;; cur holds the characters of the current piece, in order
          (define (split/acc loc cur)
            (cond [(empty? loc) (list (list->string cur))]
                  [(char=? (first loc) c)
                   (cons (list->string cur) (split/acc (rest loc) empty))]
                  [else (split/acc (rest loc) (append cur (list (first loc))))]))]
    (split/acc (string->list str) empty)))
(check-expect (split-on #\, "a,bc,,d") (list "a" "bc" "" "d"))
(check-expect (split-on #\, "") (list ""))
(check-expect (split-on #\- "-x-") (list "" "x" ""))
(check-expect (split-on #\space "no spaces") (list "no" "spaces"))
(check-expect (split-on #\; "abc") (list "abc"))
;; equally good: keep the current piece reversed, reverse when it is emitted
(define (split-on/rev c str)
  (local [(define (split/acc loc rcur)
            (cond [(empty? loc) (list (list->string (reverse rcur)))]
                  [(char=? (first loc) c)
                   (cons (list->string (reverse rcur)) (split/acc (rest loc) empty))]
                  [else (split/acc (rest loc) (cons (first loc) rcur))]))]
    (split/acc (string->list str) empty)))
(check-expect (split-on/rev #\, "a,bc,,d") (list "a" "bc" "" "d"))
(check-expect (split-on/rev #\, "") (list ""))

;;
;; Q8  Two lists: repeating elements
;;
;; (a) repeat-each: (listof Any) (listof Nat) -> (listof Any)
;;     Requires: lst and counts have the same length
;; (b)
(define (repeat-each lst counts)
  (cond [(empty? lst) empty]
        [(zero? (first counts)) (repeat-each (rest lst) (rest counts))]
        [else (cons (first lst)
                    (repeat-each lst (cons (sub1 (first counts))
                                           (rest counts))))]))
(check-expect (repeat-each (list 'a 'b 'c) (list 2 0 3)) (list 'a 'a 'c 'c 'c))
(check-expect (repeat-each empty empty) empty)
(check-expect (repeat-each (list 7) (list 0)) empty)
(check-expect (repeat-each (list "x" 1) (list 1 2)) (list "x" 1 1))
;; helper version (also full marks)
(define (copies x n tail)
  (cond [(zero? n) tail]
        [else (cons x (copies x (sub1 n) tail))]))
(define (repeat-each/h lst counts)
  (cond [(empty? lst) empty]
        [else (copies (first lst) (first counts)
                      (repeat-each/h (rest lst) (rest counts)))]))
(check-expect (repeat-each/h (list 'a 'b 'c) (list 2 0 3)) (list 'a 'a 'c 'c 'c))

;;
;; Q9  Sorting and producing functions
;;
;; A Suit is (anyof 'spade 'heart 'diamond 'club)
;; A Rank is (anyof 2 3 4 5 6 7 8 9 10 'jack 'queen 'king 'ace)
;; A Card is a (list Suit Rank)
(define (suit-value s)
  (cond [(symbol=? s 'club) 0]
        [(symbol=? s 'diamond) 1]
        [(symbol=? s 'heart) 2]
        [else 3]))
(check-expect (map suit-value (list 'club 'diamond 'heart 'spade)) (list 0 1 2 3))
;; (a) sort-hand: (listof Card) -> (listof Card)
(define (sort-hand hand)
  (local [(define (rank-value r)
            (cond [(number? r) r]
                  [(symbol=? r 'jack) 11]
                  [(symbol=? r 'queen) 12]
                  [(symbol=? r 'king) 13]
                  [else 14]))]
    (sort hand
          (lambda (c1 c2)
            (or (< (rank-value (second c1)) (rank-value (second c2)))
                (and (= (rank-value (second c1)) (rank-value (second c2)))
                     (< (suit-value (first c1)) (suit-value (first c2)))))))))
(define hand1 (list (list 'heart 'king) (list 'spade 3) (list 'club 'king)
                    (list 'diamond 'ace) (list 'heart 3)))
(check-expect (sort-hand hand1)
              (list (list 'heart 3) (list 'spade 3) (list 'club 'king)
                    (list 'heart 'king) (list 'diamond 'ace)))
(check-expect (sort-hand (list (list 'spade 'queen) (list 'club 'jack) (list 'heart 10)))
              (list (list 'heart 10) (list 'club 'jack) (list 'spade 'queen)))
(check-expect (sort-hand empty) empty)
;; (a) alternative: stable two-pass (secondary key first)
(define (sort-hand/2 hand)
  (local [(define (rank-value r)
            (cond [(number? r) r] [(symbol=? r 'jack) 11] [(symbol=? r 'queen) 12]
                  [(symbol=? r 'king) 13] [else 14]))]
    (sort (sort hand (lambda (c1 c2) (< (suit-value (first c1)) (suit-value (first c2)))))
          (lambda (c1 c2) (< (rank-value (second c1)) (rank-value (second c2)))))))
(check-expect (sort-hand/2 hand1) (sort-hand hand1))

;; (b) make-sorter: (X -> Num) -> ((listof X) -> (listof X))
(define (make-sorter key)
  (lambda (lst) (sort lst (lambda (a b) (< (key a) (key b))))))
(check-expect ((make-sorter abs) (list 3 -1 -4 2)) (list -1 2 3 -4))
(check-expect ((make-sorter second) (list (list 'x 2) (list 'y 1) (list 'z 2)))
              (list (list 'y 1) (list 'x 2) (list 'z 2)))
(check-expect ((make-sorter (lambda (x) (- x))) (list 1 3 2)) (list 3 2 1))
(check-expect ((make-sorter abs) empty) empty)
