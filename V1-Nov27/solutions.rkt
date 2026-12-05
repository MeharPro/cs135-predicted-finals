#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam: solution code
;; Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1D 2D 3E 4B 5C 6C 7A 8C 9E 10B 11D 12E 13B 14A 15A 16E 17B 18C 19A 20D 21D 22A 23C
;;

;; MC1: only D is not a valid step (leftmost z must be replaced first)
(define z 3)
(check-expect (+ (* 2 z) (- z 1)) 8)

;; MC2: only D produces an error
(check-expect (cond [false (first empty)] [true 'ok] [(/ 1 0) 'bad]) 'ok)
(check-expect (and false (/ 1 0)) false)
(check-expect (or true (first empty)) true)
(check-expect (cond [(> 3 4) (/ 1 0)] [else 7]) 7)
(check-error (and (symbol? 'a) (symbol=? 'a 42)))

;; MC4: f1 linear (append's first arg has length 1), f2 quadratic
(define (f1 lst) (cond [(empty? lst) empty]
                       [else (append (list (first lst)) (f1 (rest lst)))]))
(define (f2r lst) (cond [(empty? lst) empty]
                        [else (append (f2r (rest lst)) (list (first lst)))]))
(check-expect (f1 (list 1 2 3)) (list 1 2 3))
(check-expect (f2r (list 1 2 3)) (list 3 2 1))

;; MC3
(check-expect (append (list 1 (list 2)) (cons 3 empty)) (list 1 (list 2) 3))

;; MC6
(check-expect (char<? #\a #\B) false)
(check-expect (string<? "plan" "plane") true)       ; answer C
(check-expect (string=? "Abc" "abc") false)
(check-expect (char=? (first (string->list "cs")) #\s) false)
(check-expect (string<? "zebra" "Zebra") false)

;; MC7: BST built by bst-add in order 5 2 8 6 9 1, then bt-path to 6
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
(define (bt-contains? label bt)
  (cond [(empty? bt) false]
        [(= (get-label bt) label) true]
        [else (or (bt-contains? label (get-left bt))
                  (bt-contains? label (get-right bt)))]))
(define (bt-path label bt)
  (cond [(empty? bt) empty]
        [(= (get-label bt) label) (list 'found)]
        [(bt-contains? label (get-left bt))
         (cons 'left (bt-path label (get-left bt)))]
        [(bt-contains? label (get-right bt))
         (cons 'right (bt-path label (get-right bt)))]
        [else empty]))
(define (bst-add n bst)
  (cond [(empty? bst) (mk-node n empty empty)]
        [(= (get-label bst) n) bst]
        [(> (get-label bst) n)
         (mk-node (get-label bst) (bst-add n (get-left bst)) (get-right bst))]
        [else (mk-node (get-label bst) (get-left bst) (bst-add n (get-right bst)))]))
(define mc7-tree
  (foldl bst-add empty (list 5 2 8 6 9 1)))
(check-expect (bt-path 6 mc7-tree) (list 'right 'left 'found))

;; MC8
(define (atom? x) (not (list? x)))
(define (flatten lst)
  (cond [(empty? lst) lst]
        [(atom? (first lst)) (cons (first lst) (flatten (rest lst)))]
        [else (append (flatten (first lst)) (flatten (rest lst)))]))
(check-expect (length (flatten (list 1 (list empty "two" (list 'three)) empty))) 3)

;; MC9
(define x 10)
(define (f9 y)
  (local [(define x (* y 2))
          (define (g z) (+ x z))]
    (g x)))
(check-expect (f9 3) 12)

;; MC10
(check-expect ((lambda (f x) (f (f x))) (lambda (y) (* y 3)) 2) 18)

;; MC11
(define (make-scaler k)
  (local [(define (scale x) (* k x))]
    scale))
(define triple (make-scaler 3))
(check-expect (triple 4) 12)
(check-expect ((make-scaler 4) 3) 12)
(check-expect ((make-scaler 2) (triple 2)) 12)
(check-expect ((lambda (h) (h 4)) triple) 12)
;; (make-scaler 12) produces a function, not 12  -> answer D

;; MC12
(define (twice f) (lambda (x) (f (f x))))
(check-expect ((twice add1) 5) 7)

;; MC13
(check-expect (foldl string-append "!" (list "a" "b" "c")) "cba!")
(check-expect (foldr string-append "!" (list "a" "b" "c")) "abc!")

;; MC14
(check-expect (map + (build-list 4 sqr) (build-list 4 (lambda (i) (- 3 i))))
              (list 3 3 5 9))

;; MC15
(define people (list (list "Ana" 3) (list "Bo" 1) (list "Cy" 3) (list "Di" 1)))
(check-expect (sort people (lambda (a b) (< (second a) (second b))))
              (list (list "Bo" 1) (list "Di" 1) (list "Ana" 3) (list "Cy" 3)))

;; MC17 support: f2 (Euclid) terminates even when n < m
(define (f2 n m) (cond [(zero? m) n] [else (f2 m (remainder n m))]))
(check-expect (f2 3 5) 1)
(check-expect (f2 100 85) 5)

;; MC23
(define (h1 n) (cond [(zero? n) 1] [else (+ (h1 (sub1 n)) (h1 (sub1 n)))]))
(define (h2 n) (cond [(zero? n) 1] [else (local [(define r (h2 (sub1 n)))] (+ r r))]))
(check-expect (h1 10) (h2 10))
(check-expect (h2 10) 1024)

;;
;; Q2  Stepping (final values)
;;
(define (f2a a)
  (local [(define b (* a a))]
    (+ a b)))
(check-expect (f2a 3) 12)
(check-expect ((lambda (x y) (+ x (* y y))) (+ 1 1) 3) 11)
(define t 5)
(check-expect (cond [(and (> t 3) (< t 4)) 'low]
                    [(or (= t 5) (/ t 0)) 'five]
                    [else 'other])
              'five)

;;
;; Q3  Binary search tree dictionaries
;;
;; A BSTD is one of
;; * empty
;; * (list (list Str Nat) BSTD BSTD)
;; Requires: key of a node is string> every key in its left subtree
;;           and string< every key in its right subtree
(define (mk-bstd key value left right) (list (list key value) left right))
(define (get-key t) (first (first t)))
(define (get-value t) (second (first t)))
(define (bstd-left t) (second t))
(define (bstd-right t) (third t))

(define stock
  (mk-bstd "lime" 4
           (mk-bstd "fig" 0 (mk-bstd "apple" 7 empty empty) empty)
           (mk-bstd "pear" 2 empty (mk-bstd "plum" 9 empty empty))))

;; (a) bstd-lookup: Str BSTD -> (anyof Nat false)
;; (b)
(define (bstd-lookup key t)
  (cond [(empty? t) false]
        [(string=? key (get-key t)) (get-value t)]
        [(string<? key (get-key t)) (bstd-lookup key (bstd-left t))]
        [else (bstd-lookup key (bstd-right t))]))
(check-expect (bstd-lookup "plum" stock) 9)
(check-expect (bstd-lookup "fig" stock) 0)
(check-expect (bstd-lookup "kiwi" stock) false)
(check-expect (bstd-lookup "kiwi" empty) false)

;; (c) bstd-set: Str Nat BSTD -> BSTD
(define (bstd-set key value t)
  (cond [(empty? t) (mk-bstd key value empty empty)]
        [(string=? key (get-key t))
         (mk-bstd key value (bstd-left t) (bstd-right t))]
        [(string<? key (get-key t))
         (mk-bstd (get-key t) (get-value t)
                  (bstd-set key value (bstd-left t)) (bstd-right t))]
        [else (mk-bstd (get-key t) (get-value t)
                       (bstd-left t) (bstd-set key value (bstd-right t)))]))
(check-expect (bstd-set "x" 1 empty) (list (list "x" 1) empty empty))
(check-expect (bstd-lookup "fig" (bstd-set "fig" 12 stock)) 12)
(check-expect (bstd-set "kiwi" 3 stock)
              (mk-bstd "lime" 4
                       (mk-bstd "fig" 0 (mk-bstd "apple" 7 empty empty)
                                (mk-bstd "kiwi" 3 empty empty))
                       (mk-bstd "pear" 2 empty (mk-bstd "plum" 9 empty empty))))
(check-expect (bstd-set "zucchini" 1 empty) (mk-bstd "zucchini" 1 empty empty))
(check-expect (bstd-lookup "zucchini" (bstd-set "zucchini" 5 stock)) 5)

;;
;; Q4  General trees
;;
;; An NTree is one of  * Num  * (cons NTree (listof NTree))
(define nt-eg (list 6 (list 8 9 3) (list 1 (list 5 2) 7) 4))

;; (a) nt-depth: NTree -> Nat   (explicit-recursion version)
(define (nt-depth nt)
  (cond [(number? nt) 0]
        [else (add1 (max-depth nt))]))
;; max-depth: (listof NTree) -> Nat     Requires: non-empty
(define (max-depth lont)
  (cond [(empty? (rest lont)) (nt-depth (first lont))]
        [else (max (nt-depth (first lont)) (max-depth (rest lont)))]))
(check-expect (nt-depth 7) 0)
(check-expect (nt-depth (list 1 2 3)) 1)
(check-expect (nt-depth nt-eg) 3)
(check-expect (nt-depth (list (list (list (list 1))))) 4)

;; (a) alternative with abstract list functions
(define (nt-depth/alf nt)
  (cond [(number? nt) 0]
        [else (add1 (foldr max 0 (map nt-depth/alf nt)))]))
(check-expect (nt-depth/alf nt-eg) 3)
(check-expect (nt-depth/alf 7) 0)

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
(check-expect (eval (list '* 2 (list '+ 1 3) (list '+))) 0)
(check-expect (eval (list '+ (list '*) (list '* 5))) 6)

;; (c) count-ops: AExp -> Nat  (mutual recursion)
(define (count-ops exp)
  (cond [(number? exp) 0]
        [else (add1 (count-ops/list (rest exp)))]))
;; count-ops/list: (listof AExp) -> Nat
(define (count-ops/list loe)
  (cond [(empty? loe) 0]
        [else (+ (count-ops (first loe)) (count-ops/list (rest loe)))]))
(check-expect (count-ops 42) 0)
(check-expect (count-ops (list '+)) 1)
(check-expect (count-ops (list '+ (list '* 4 2) 3 (list '+ 5 1 2) 2)) 3)
(check-expect (count-ops (list '* (list '+ (list '* 1) 2) (list '+))) 4)

;;
;; Q5  Abstract list functions (no explicit recursion)
;;
;; (a)
(define (count-if pred? lst)
  (foldr (lambda (x rsf) (cond [(pred? x) (add1 rsf)] [else rsf])) 0 lst))
(check-expect (count-if even? (list 1 2 4 7 8)) 3)
(check-expect (count-if even? empty) 0)

;; A Record is a (list Str Nat)   (name, mark out of 100)
(define class1 (list (list "Ana" 48) (list "Bo" 91) (list "Cy" 50)
                     (list "Di" 91) (list "Ed" 12)))
;; (b) passed: (listof Record) -> (listof Str)
(define (passed lor)
  (map first (filter (lambda (r) (>= (second r) 50)) lor)))
(check-expect (passed class1) (list "Bo" "Cy" "Di"))
(check-expect (passed empty) empty)

;; (c) top-student: (listof Record) -> Str    Requires: lor non-empty
(define (top-student lor)
  (first (foldr (lambda (r best) (cond [(>= (second r) (second best)) r]
                                       [else best]))
                (first lor) lor)))       ; fold the WHOLE list; the base sits at the far right
(check-expect (top-student class1) "Bo")
(check-expect (top-student (list (list "Zed" 3))) "Zed")
(check-expect (top-student (list (list "A" 1) (list "B" 2) (list "C" 2))) "B")
(check-expect (top-student (list (list "A" 2) (list "B" 2))) "A")   ; first record ties
;; (c) alternative with foldl: left to right from the first record, strict >
(define (top-student/foldl lor)
  (first (foldl (lambda (r best) (cond [(> (second r) (second best)) r]
                                       [else best]))
                (first lor) (rest lor))))
(check-expect (top-student/foldl class1) "Bo")
(check-expect (top-student/foldl (list (list "A" 2) (list "B" 2))) "A")
(check-expect (top-student/foldl (list (list "A" 1) (list "B" 2) (list "C" 2))) "B")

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
(define g6 '((A (B C)) (B (D)) (C (D E)) (D ()) (E (B))))
;; (a)
(check-expect (find-path 'A 'E g6) '(A C E))
(check-expect (find-path 'E 'D g6) '(E B D))
(check-expect (find-path 'D 'A g6) empty)

;; (b) in-neighbours: Sym Graph -> (listof Sym)
(define (in-neighbours v g)
  (map first
       (filter (lambda (entry)
                 (not (empty? (filter (lambda (w) (symbol=? w v))
                                      (second entry)))))
               g)))
(check-expect (in-neighbours 'D g6) '(B C))
(check-expect (in-neighbours 'B g6) '(A E))
(check-expect (in-neighbours 'A g6) empty)
(check-expect (in-neighbours 'Q empty) empty)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) runs: Str -> (listof (list Char Nat))
;; (b)
(define (runs str)
  (local [;; runs/acc: (listof Char) Char Nat -> (listof (list Char Nat))
          (define (runs/acc loc cur n)
            (cond [(empty? loc) (list (list cur n))]
                  [(char=? (first loc) cur) (runs/acc (rest loc) cur (add1 n))]
                  [else (cons (list cur n) (runs/acc (rest loc) (first loc) 1))]))
          (define chars (string->list str))]
    (cond [(empty? chars) empty]
          [else (runs/acc (rest chars) (first chars) 1)])))
(check-expect (runs "") empty)
(check-expect (runs "z") (list (list #\z 1)))
(check-expect (runs "aaabccdd")
              (list (list #\a 3) (list #\b 1) (list #\c 2) (list #\d 2)))
(check-expect (runs "abab") (list (list #\a 1) (list #\b 1) (list #\a 1) (list #\b 1)))
(check-expect (runs "  !!") (list (list #\space 2) (list #\! 2)))

;;
;; Q8  Two sorted association lists (merge pattern)
;;
;; A SAL is a (listof (list Nat Num))
;; Requires: keys are strictly increasing
;; (a) add-sals: SAL SAL -> SAL
;; (b)
(define (add-sals s1 s2)
  (cond [(empty? s1) s2]
        [(empty? s2) s1]
        [(< (first (first s1)) (first (first s2)))
         (cons (first s1) (add-sals (rest s1) s2))]
        [(> (first (first s1)) (first (first s2)))
         (cons (first s2) (add-sals s1 (rest s2)))]
        [else (cons (list (first (first s1))
                          (+ (second (first s1)) (second (first s2))))
                    (add-sals (rest s1) (rest s2)))]))
(check-expect (add-sals empty (list (list 3 1))) (list (list 3 1)))
(check-expect (add-sals (list (list 3 1)) empty) (list (list 3 1)))
(check-expect (add-sals (list (list 1 10) (list 4 5))
                        (list (list 2 7) (list 4 1) (list 9 3)))
              (list (list 1 10) (list 2 7) (list 4 6) (list 9 3)))
(check-expect (add-sals (list (list 5 2)) (list (list 5 -2)))
              (list (list 5 0)))

;;
;; Q9  Sorting and producing functions
;;
;; (a) rank: (listof Record) -> (listof Record)
(define (rank lor)
  (sort (sort lor (lambda (a b) (string<? (first a) (first b))))
        (lambda (a b) (> (second a) (second b)))))
(check-expect (rank class1)
              (list (list "Bo" 91) (list "Di" 91) (list "Cy" 50)
                    (list "Ana" 48) (list "Ed" 12)))
(check-expect (rank (list (list "Di" 91) (list "Bo" 91)))
              (list (list "Bo" 91) (list "Di" 91)))
;; (a) single-comparator alternative
(define (rank/v2 lor)
  (sort lor (lambda (a b) (or (> (second a) (second b))
                              (and (= (second a) (second b))
                                   (string<? (first a) (first b)))))))
(check-expect (rank/v2 class1) (rank class1))

;; (b) make-curver: Nat Nat -> ((listof Record) -> (listof Record))
(define (make-curver bonus cap)
  (lambda (lor)
    (map (lambda (r) (list (first r) (min cap (+ (second r) bonus)))) lor)))
(check-expect ((make-curver 5 95) class1)
              (list (list "Ana" 53) (list "Bo" 95) (list "Cy" 55)
                    (list "Di" 95) (list "Ed" 17)))
(check-expect ((make-curver 0 100) class1) class1)
(check-expect ((make-curver 10 60) empty) empty)
