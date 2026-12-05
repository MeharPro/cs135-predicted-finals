#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 3 (write on Tue Dec 1)
;; Solution code. Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1C 2A 3D 4E 5B 6C 7E 8A 9D 10B 11A 12C 13E 14B 15D 16A 17C 18E 19D 20B 21A 22C 23D
;;

;; MC1: only C is a single valid step (L03 cond rules). Values agree:
(check-expect (cond [false 'a] [(< 1 2) 'b] [else 'c]) 'b)
(check-expect (cond [(< 1 2) 'b] [else 'c]) 'b)

;; MC2: only A is false
(check-expect (and (not (= 1 2)) (or (> 1 2) (not (< 1 2)))) false)   ; A
(check-expect (or (and false (/ 1 0)) (not false)) true)              ; B
(check-expect (not (and (< 1 2) (> 1 2))) true)                       ; C
(check-expect (and (or (= 1 1) (/ 1 0)) (not (> 1 2))) true)          ; D
(check-expect (or (not (or false false)) (/ 1 0)) true)               ; E

;; MC3 (answer D)
(define lst3 (list (list 'a (list 'b 'c)) (list 'd) 'e))
(check-expect (second (first lst3)) (list 'b 'c))

;; MC4: reverse (linear) applied once per recursive application -> quadratic (E)
(define (zigzag lst)
  (cond [(empty? lst) empty]
        [else (reverse (cons (first lst) (zigzag (rest lst))))]))
(check-expect (zigzag (list 1 2 3 4)) (list 2 4 3 1))

;; MC5: L09 merge keeps both copies of equal elements (answer B)
(define (merge lst1 lst2)
  (cond [(empty? lst1) lst2]
        [(empty? lst2) lst1]
        [(< (first lst1) (first lst2))
         (cons (first lst1) (merge (rest lst1) lst2))]
        [(> (first lst1) (first lst2))
         (cons (first lst2) (merge lst1 (rest lst2)))]
        [else (cons (first lst1)
                    (cons (first lst2)
                          (merge (rest lst1) (rest lst2))))]))
(check-expect (merge (list 1 3 3 8) (list 2 3 9)) (list 1 2 3 3 3 8 9))

;; MC6: L12 lookup produces empty on failure (answer C)
(define (lookup key al)
  (cond [(empty? al) empty]
        [(string=? (first (first al)) key) (second (first al))]
        [else (lookup key (rest al))]))
(define courses (list (list "cs" 135) (list "math" 135) (list "phys" 121)))
(check-expect (lookup "chem" courses) empty)
(check-expect (lookup "phys" courses) 121)

;; MC7: 7 nodes, height 4 (answer E); bt-height is defined in Q3 below
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
(define (count-nodes bt)
  (cond [(empty? bt) 0]
        [else (+ 1 (count-nodes (get-left bt)) (count-nodes (get-right bt)))]))
(define t7
  (mk-node 4
           (mk-node 2 empty (mk-node 3 empty empty))
           (mk-node 9
                    (mk-node 7 (mk-node 5 empty empty) empty)
                    (mk-node 12 empty empty))))
(check-expect (count-nodes t7) 7)
(check-expect (bt-height t7) 4)

;; MC8: only A is true (strings are atoms, empty is not)
(define (atom? x) (not (list? x)))
(check-expect (atom? (first (list "x" 'y))) true)
(check-expect (map atom? (list empty (rest (list 5)) (list empty) (list "a")))
              (list false false false false))

;; MC9: conceptual (L16 slide 16), answer D

;; MC10 (answer B)
(check-expect (map (lambda (p) (+ (first p) (second p))) (list (list 1 2) (list 3 4) (list 5 6)))
              (list 3 7 11))

;; MC11: second step of ((make-adder 3) 4) is ((lambda (m) (+ 3 m)) 4) (answer A)
(define (make-adder n) (lambda (m) (+ n m)))
(check-expect ((make-adder 3) 4) 7)
(check-expect (((lambda (n) (lambda (m) (+ n m))) 3) 4) 7)            ; first step
(check-expect ((lambda (m) (+ 3 m)) 4) 7)                             ; second step

;; MC12: only C has contract Num -> (Num -> Num)
(define (f12 x) (lambda (y) (* x y)))
(check-expect ((f12 3) 4) 12)

;; MC13 (answer E)
(check-expect (foldl - 0 (list 1 2 3 4)) 2)
(check-expect (foldr - 0 (list 1 2 3 4)) -2)                          ; option B

;; MC14 (answer B): #\M (77) comes before #\m (109)
(check-expect (filter (lambda (s) (string<? s "m")) (list "kiwi" "Mango" "pear" "apple" "m"))
              (list "kiwi" "Mango" "apple"))

;; MC15: secondary key first, primary key last (answer D)
(define (by-name r1 r2) (string<? (first r1) (first r2)))
(define (by-year r1 r2) (< (second r1) (second r2)))
(define recs (list (list "Di" 2025) (list "Al" 2026) (list "Cy" 2025) (list "Bo" 2026)))
(check-expect (sort (sort recs by-name) by-year)
              (list (list "Cy" 2025) (list "Di" 2025) (list "Al" 2026) (list "Bo" 2026)))
(check-expect (sort (sort recs by-year) by-name)                      ; option A is wrong
              (list (list "Al" 2026) (list "Bo" 2026) (list "Cy" 2025) (list "Di" 2025)))
(check-expect (sort recs by-year)                                     ; option B is wrong
              (list (list "Di" 2025) (list "Cy" 2025) (list "Al" 2026) (list "Bo" 2026)))

;; MC16: 6 edges, cycle A -> D -> A, so not a DAG (answer A)
(define (neighbours v g)
  (cond [(empty? g) empty]
        [(symbol=? v (first (first g))) (second (first g))]
        [else (neighbours v (rest g))]))
(define g16 '((A (B C D)) (B (D)) (C ()) (D (A C)) (E ())))
(check-expect (foldr + 0 (map (lambda (e) (length (second e))) g16)) 6)
(check-expect (list (neighbours 'A g16) (neighbours 'D g16)) '((B C D) (A C)))

;; MC17: both compute F(n); fibonacci exponential, fibonacci2 linear (answer C)
(define (fibonacci n)
  (cond [(zero? n) 0]
        [(= n 1) 1]
        [else (+ (fibonacci (sub1 n)) (fibonacci (- n 2)))]))
(define (fastfib a b n)
  (cond [(zero? n) a]
        [else (fastfib b (+ a b) (sub1 n))]))
(define (fibonacci2 n) (fastfib 0 1 n))
(check-expect (map fibonacci (list 0 1 6 10)) (map fibonacci2 (list 0 1 6 10)))
(check-expect (fibonacci2 10) 55)

;; MC18 (answer E)
(define (keep-next lst)
  (cond [(empty? lst) empty]
        [else (cons (first lst) (skip-next (rest lst)))]))
(define (skip-next lst)
  (cond [(empty? lst) empty]
        [else (keep-next (rest lst))]))
(check-expect (skip-next (list 'a 'b 'c 'd 'e 'f 'g)) (list 'b 'd 'f))
(check-expect (keep-next (skip-next (list 'a 'b 'c 'd 'e 'f 'g))) (list 'b 'f))

;; MC19: (+ 10 (random 5)) is one of 10..14 (answer D)
(check-expect (<= 10 (+ 10 (random 5)) 14) true)
(check-expect (length (filter (lambda (v) (or (< v 10) (> v 14)))
                              (build-list 200 (lambda (i) (+ 10 (random 5))))))
              0)

;; MC20: seed 0 stays 0 (answer B)
(define (middle-square-4 n)
  (quotient (remainder (sqr n) 1000000) 100))
(check-expect (middle-square-4 0) 0)
(check-expect (middle-square-4 (middle-square-4 0)) 0)

;; MC21: conceptual (L22), answer A

;; MC22: Church numerals (answer C)
(define zero (lambda (f) (lambda (x) x)))
(define successor (lambda (n) (lambda (f) (lambda (x) (f ((n f) x))))))
(define one (successor zero))
(define two (successor one))
(check-expect ((two add1) 0) 2)
(check-expect ((two (lambda (x) (* 3 x))) 1) 9)

;; MC23: (t 4) applies t 9 times (answer D)
(define (t n)
  (cond [(< n 2) 1]
        [else (+ (t (- n 1)) (t (- n 2)))]))
(define (t-calls n)                        ; number of applications of t
  (cond [(< n 2) 1]
        [else (+ 1 (t-calls (- n 1)) (t-calls (- n 2)))]))
(check-expect (t 4) 5)
(check-expect (t-calls 4) 9)

;;
;; Q2  Stepping (final values)
;;
(define (h x y)
  (local [(define s (- x y))]
    (* s (+ s y))))
(check-expect (h 7 2) 35)
(check-expect (+ 10 (first (filter (lambda (x) (> x 2)) (list 1 3 5)))) 13)
(define m 4)
(check-expect (cond [(> m 5) 'big]
                    [(even? m) (cond [(= m 2) 'two]
                                     [else 'even])]
                    [else 'odd])
              'even)

;;
;; Q3  Binary trees
;;
;; A BT is one of * empty * (list Any BT BT)
(define bt3
  (mk-node 'a
           (mk-node 'b (mk-node 'd empty empty) empty)
           (mk-node 'c empty (mk-node 'e empty (mk-node 'f empty empty)))))

;; (a) bt-height: BT -> Nat
;; (b)
(define (bt-height bt)
  (cond [(empty? bt) 0]
        [else (add1 (max (bt-height (get-left bt)) (bt-height (get-right bt))))]))
(check-expect (bt-height bt3) 4)
(check-expect (bt-height empty) 0)
(check-expect (bt-height (mk-node 1 empty empty)) 1)
(check-expect (bt-height (mk-node 1 (mk-node 2 empty empty) empty)) 2)

;; (b) alternative with local (also full marks)
(define (bt-height/v2 bt)
  (cond [(empty? bt) 0]
        [else (local [(define hl (bt-height/v2 (get-left bt)))
                      (define hr (bt-height/v2 (get-right bt)))]
                (cond [(> hl hr) (add1 hl)]
                      [else (add1 hr)]))]))
(check-expect (bt-height/v2 bt3) 4)
(check-expect (bt-height/v2 (mk-node 1 (mk-node 2 empty empty) empty)) 2)

;; (c) bt-mirror: BT -> BT
(define (bt-mirror bt)
  (cond [(empty? bt) empty]
        [else (mk-node (get-label bt)
                       (bt-mirror (get-right bt))
                       (bt-mirror (get-left bt)))]))
(check-expect (bt-mirror empty) empty)
(check-expect (bt-mirror (mk-node 1 (mk-node 2 empty empty) empty))
              (mk-node 1 empty (mk-node 2 empty empty)))
(check-expect (bt-mirror bt3)
              (mk-node 'a
                       (mk-node 'c (mk-node 'e (mk-node 'f empty empty) empty) empty)
                       (mk-node 'b empty (mk-node 'd empty empty))))
(check-expect (bt-mirror (bt-mirror bt3)) bt3)

;;
;; Q4  General trees and (listof Any)
;;
;; An NTree is one of * Num * (cons NTree (listof NTree))
(define nt4 (list (list 3 (list 7)) 2 (list 4 (list 6 5))))

;; (a) nt-contains?: Num NTree -> Bool   (L15 template)
(define (nt-contains? n nt)
  (cond [(number? nt) (= n nt)]
        [(empty? (rest nt)) (nt-contains? n (first nt))]
        [else (or (nt-contains? n (first nt))
                  (nt-contains? n (rest nt)))]))
(check-expect (nt-contains? 6 nt4) true)
(check-expect (nt-contains? 1 nt4) false)
(check-expect (nt-contains? 3 3) true)
(check-expect (nt-contains? 4 3) false)
(check-expect (nt-contains? 7 (list (list 7))) true)

;; (a) alternative with abstract list functions
(define (nt-contains?/alf n nt)
  (cond [(number? nt) (= n nt)]
        [else (foldr (lambda (sub rsf) (or (nt-contains?/alf n sub) rsf)) false nt)]))
(check-expect (nt-contains?/alf 6 nt4) true)
(check-expect (nt-contains?/alf 1 nt4) false)

;; (b)
(define (flatten lst)
  (cond [(empty? lst) lst]
        [(atom? (first lst)) (cons (first lst) (flatten (rest lst)))]
        [else (append (flatten (first lst)) (flatten (rest lst)))]))
(check-expect (flatten (list "ab" (list empty (list "c" empty 'd)) (list (list empty)) 4))
              (list "ab" "c" 'd 4))
(check-expect (length (flatten (list "ab" (list empty (list "c" empty 'd))
                                     (list (list empty)) 4)))
              4)

;; (c) count-syms: (listof Any) -> Nat   (mutual recursion)
(define (count-syms lst)
  (cond [(empty? lst) 0]
        [else (+ (count-syms/elem (first lst)) (count-syms (rest lst)))]))
;; count-syms/elem: Any -> Nat
(define (count-syms/elem x)
  (cond [(symbol? x) 1]
        [(list? x) (count-syms x)]
        [else 0]))
(check-expect (count-syms (list 'a (list "b" 'c (list 'd 3)) empty 'e)) 4)
(check-expect (count-syms empty) 0)
(check-expect (count-syms (list "x" #\y 'z true)) 1)
(check-expect (count-syms (list (list (list 'deep)))) 1)

;;
;; Q5  Abstract list functions (no explicit recursion, no named helpers)
;;
;; (a)
(define (squares n)
  (build-list n (lambda (i) (sqr (add1 i)))))
(check-expect (squares 4) (list 1 4 9 16))
(check-expect (squares 0) empty)

;; (b) average-of-positives: (listof Num) -> Num
;; Requires: lon contains at least one positive number
(define (average-of-positives lon)
  (/ (foldr + 0 (filter (lambda (x) (> x 0)) lon))
     (length (filter (lambda (x) (> x 0)) lon))))
(check-expect (average-of-positives (list 3 -2 0 5 10)) 6)
(check-expect (average-of-positives (list 7)) 7)
(check-expect (average-of-positives (list 1 2 -10)) 3/2)

;; (c) longest-string: (listof Str) -> Str
;; Requires: los is non-empty
(define (longest-string los)
  (foldr (lambda (s best) (cond [(>= (length (string->list s))
                                     (length (string->list best))) s]
                                [else best]))
         "" los))
(check-expect (longest-string (list "fig" "kiwi" "plum" "apple" "pear")) "apple")
(check-expect (longest-string (list "fig" "kiwi" "plum" "date")) "kiwi")
(check-expect (longest-string (list "ab" "cd")) "ab")
(check-expect (longest-string (list "")) "")
(check-expect (longest-string (list "a" "bcd" "efg")) "bcd")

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
(define g6 '((A (B C)) (B (D)) (C (D)) (D ()) (E (A))))
;; (a)
(check-expect (find-path 'A 'E g6) empty)
(check-expect (find-path 'E 'D g6) '(E A B D))
;; trace helper: the origins find-path is applied to, in order (confirms A B D C D)
(define (origins orig dest g)
  (cond [(symbol=? orig dest) (list orig)]
        [else (cons orig (origins/list (neighbours orig g) dest g))]))
(define (origins/list nbrs dest g)
  (cond [(empty? nbrs) empty]
        [else (local [(define path (find-path (first nbrs) dest g))]
                (cond [(empty? path) (append (origins (first nbrs) dest g)
                                             (origins/list (rest nbrs) dest g))]
                      [else (origins (first nbrs) dest g)]))]))
(check-expect (origins 'A 'E g6) '(A B D C D))

;; (b) count-edges: Graph -> Nat   (self-loops not counted)
(define (count-edges g)
  (foldr + 0
         (map (lambda (e)
                (length (filter (lambda (w) (not (symbol=? w (first e)))) (second e))))
              g)))
(check-expect (count-edges g6) 5)
(check-expect (count-edges '((A (A B)) (B (C)) (C (C A)))) 3)
(check-expect (count-edges empty) 0)
(check-expect (count-edges '((X (X)))) 0)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) count-words: Str -> Nat
;; (b)
(define (count-words s)
  (local [;; cw/acc: (listof Char) Bool Nat -> Nat
          ;; in-word?: is the previous character part of a word?  n: words so far
          (define (cw/acc loc in-word? n)
            (cond [(empty? loc) n]
                  [(char=? (first loc) #\space) (cw/acc (rest loc) false n)]
                  [in-word? (cw/acc (rest loc) true n)]
                  [else (cw/acc (rest loc) true (add1 n))]))]
    (cw/acc (string->list s) false 0)))
(check-expect (count-words "  the quick  brown fox ") 4)
(check-expect (count-words "") 0)
(check-expect (count-words "   ") 0)
(check-expect (count-words "hi") 1)
(check-expect (count-words "a b c") 3)

;;
;; Q8  Two lists: dictionary order
;;
;; (a) lex<?: (listof Nat) (listof Nat) -> Bool
;; (b)
(define (lex<? lon1 lon2)
  (cond [(empty? lon2) false]
        [(empty? lon1) true]
        [(< (first lon1) (first lon2)) true]
        [(> (first lon1) (first lon2)) false]
        [else (lex<? (rest lon1) (rest lon2))]))
(check-expect (lex<? (list 1 2) (list 1 3 0)) true)
(check-expect (lex<? (list 1 2) (list 1 2 0)) true)
(check-expect (lex<? (list 2) (list 1 9 9)) false)
(check-expect (lex<? (list 4 5) (list 4 5)) false)
(check-expect (lex<? empty empty) false)
(check-expect (lex<? empty (list 0)) true)
(check-expect (lex<? (list 0) empty) false)

;;
;; Q9  Sorting and producing functions
;;
;; A Point is a (list Num Num)
;; (a) sort-by-distance: (listof Point) -> (listof Point)
(define (sort-by-distance lop)
  (sort lop (lambda (p q)
              (local [(define dp (+ (sqr (first p)) (sqr (second p))))
                      (define dq (+ (sqr (first q)) (sqr (second q))))]
                (or (< dp dq)
                    (and (= dp dq) (< (first p) (first q))))))))
(check-expect (sort-by-distance (list (list 3 4) (list -1 0) (list 0 5) (list 1 1) (list -5 0)))
              (list (list -1 0) (list 1 1) (list -5 0) (list 0 5) (list 3 4)))
(check-expect (sort-by-distance empty) empty)

;; (a) alternative: stable two-pass sort
(define (sort-by-distance/v2 lop)
  (sort (sort lop (lambda (p q) (< (first p) (first q))))
        (lambda (p q) (< (+ (sqr (first p)) (sqr (second p)))
                         (+ (sqr (first q)) (sqr (second q)))))))
(check-expect (sort-by-distance/v2 (list (list 3 4) (list -1 0) (list 0 5) (list 1 1) (list -5 0)))
              (list (list -1 0) (list 1 1) (list -5 0) (list 0 5) (list 3 4)))

;; (b) compose-all: (listof (X -> X)) -> (X -> X)
(define (compose-all lof)
  (foldr (lambda (f g) (lambda (x) (f (g x))))
         (lambda (x) x)
         lof))
(check-expect ((compose-all (list add1 sqr)) 3) 10)
(check-expect ((compose-all empty) 7) 7)
(check-expect ((compose-all (list (lambda (x) (* 2 x)) add1 sqr)) 3) 20)
(check-expect ((compose-all (list sqr add1)) 3) 16)
