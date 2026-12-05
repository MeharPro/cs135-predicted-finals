#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 6 (write on Mon Dec 7)
;; Solution code. Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1D 2C 3E 4B 5A 6B 7E 8C 9A 10D 11C 12E 13B 14D 15A 16B 17E 18C 19D 20A 21E 22B 23A
;;

;; MC1: only D is an error (q is used before its definition; L01).
;; A, B, C, E are complete programs that run. They are reproduced here with
;; fresh names (a top-level name can't be defined twice in one file).
(define (mc1a-f x) (mc1a-g x))          ; A: body refers to a later function: fine
(define (mc1a-g y) (* 2 y))
(check-expect (mc1a-f 3) 6)
(define mc1b-x 2)                       ; B: a parameter may reuse a global name
(define (mc1b-h mc1b-x) (+ mc1b-x 1))
(check-expect (mc1b-h 5) 6)
(define mc1c-a 4)                       ; C
(define mc1c-b (* mc1c-a mc1c-a))
(check-expect (+ mc1c-a mc1c-b) 20)
(define mc1e-n 5)                       ; E
(define (mc1e-k m) (+ m mc1e-n))
(check-expect (mc1e-k mc1e-n) 10)
;; D: (define p (+ q 1)) (define q 3) gives "q is used here before its definition"
;; (checked separately in Racket; it cannot live in this file).

;; MC2: only C is true
(check-expect (= (quotient 7 2) 3.5) false)                                  ; A
(check-expect (= (remainder 2 7) 0) false)                                   ; B
(check-expect (= (+ (* 4 (quotient 23 4)) (remainder 23 4)) 23) true)       ; C
(check-expect (= (quotient 23 4) (remainder 23 4)) false)                    ; D
(check-expect (= (remainder 20 5) 5) false)                                  ; E

;; MC3: 0 + 1 + 1 + 2 = 4  -> E
(check-expect (+ (length empty) (length (list empty)) (length (cons empty empty))
                 (length (list empty (list empty))))
              4)

;; MC4: g1 linear (constant-time helper), g2 quadratic (length each call) -> B
(define (bigger a b) (cond [(> a b) a] [else b]))
(define (g1 lst)
  (cond [(empty? lst) 0]
        [else (+ (bigger (first lst) 10) (g1 (rest lst)))]))
(define (g2 lst)
  (cond [(empty? lst) 0]
        [else (+ (length lst) (g2 (rest lst)))]))
(check-expect (g1 (list 3 20 7)) 40)
(check-expect (g2 (list 3 20 7)) 6)
(check-expect (g1 empty) 0)
(check-expect (g2 empty) 0)

;; MC5: dp checks only lst1 -> error when lst2 is shorter -> A
(define (dp lst1 lst2)
  (cond [(empty? lst1) 0]
        [else (+ (* (first lst1) (first lst2)) (dp (rest lst1) (rest lst2)))]))
(check-error (dp (list 1 2 3) (list 4 5)))
(check-expect (dp (list 1 2) (list 3 4 5)) 11)

;; MC6: only (string->list "") is empty -> B
(check-expect (string->list " ") (list #\space))
(check-expect (string->list "") empty)
(check-expect (list->string empty) "")
(check-expect (empty? (list "")) false)
(check-expect (rest (string->list "ab")) (list #\b))

;; Binary trees (L13)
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
;; number of nodes bst-contains? examines while searching for n
(define (bst-visits n bst)
  (cond [(empty? bst) 0]
        [(= (get-label bst) n) 1]
        [(> (get-label bst) n) (add1 (bst-visits n (get-left bst)))]
        [else (add1 (bst-visits n (get-right bst)))]))
;; MC7: inserting 1..7 in increasing order: every left subtree is empty -> E
(define mc7-tree (foldl bst-add empty (list 1 2 3 4 5 6 7)))
(define (all-left-empty? bt)
  (cond [(empty? bt) true]
        [else (and (empty? (get-left bt)) (all-left-empty? (get-right bt)))]))
(check-expect (all-left-empty? mc7-tree) true)                 ; E true
(check-expect (all-left-empty? (mk-node 2 (mk-node 1 empty empty) empty)) false)
(check-expect (bst-visits 7 mc7-tree) 7)                       ; E: visits all 7
(check-expect (bst-visits 9 mc7-tree) 7)
(check-expect (bst-visits 0 (mk-node 2 empty empty)) 1)
(check-expect (get-label mc7-tree) 1)                          ; A, C false
(check-expect (empty? (get-right mc7-tree)) false)             ; B false
(check-expect (equal-shape? mc7-tree (foldl bst-add empty (list 4 2 6 1 3 5 7)))
              false)                                           ; D false
;; same-shape test used only to check option D
(define (equal-shape? t1 t2)
  (cond [(and (empty? t1) (empty? t2)) true]
        [(or (empty? t1) (empty? t2)) false]
        [else (and (equal-shape? (get-left t1) (get-left t2))
                   (equal-shape? (get-right t1) (get-right t2)))]))
(check-expect (equal-shape? empty empty) true)

;; MC8: NTree with 7 leaves and 5 internal (list) nodes -> C
(define mc8-nt (list 6 (list 8 (list 9 3)) (list (list 1) 7) 4))
(define (count-leaves nt)
  (cond [(number? nt) 1]
        [else (foldr + 0 (map count-leaves nt))]))
(define (count-internal nt)
  (cond [(number? nt) 0]
        [else (add1 (foldr + 0 (map count-internal nt)))]))
(check-expect (count-leaves mc8-nt) 7)
(check-expect (count-internal mc8-nt) 5)

;; MC9: after beta, (local [(define a (* 5 2)) (define (g y) (+ a y))] (g 5));
;; alpha lifts both (a_0, g_0) and leaves (g_0 5).  Value check:
(define (f9 x)
  (local [(define a (* x 2))
          (define (g y) (+ a y))]
    (g x)))
(check-expect (f9 5) 15)

;; MC10: D swaps the parameter order -> not the same function
(define (h10 x y) (- x (* 2 y)))
(define h10a (lambda (x y) (- x (* 2 y))))
(define h10b (lambda (a b) (- a (* 2 b))))
(define (h10c p q) (- p (+ q q)))
(define h10d (lambda (y x) (- x (* 2 y))))
(define h10e (lambda (x y) (- (- x y) y)))
(check-expect (h10 10 3) 4)
(check-expect (h10a 10 3) 4)
(check-expect (h10b 10 3) 4)
(check-expect (h10c 10 3) 4)
(check-expect (h10d 10 3) -17)
(check-expect (h10e 10 3) 4)

;; MC11: ((f 2) 3) = 17 -> C
(define (f11 a) (lambda (b) (- (* a 10) b)))
(check-error (f11 2 3))                                        ; A
(check-expect ((f11 3) 2) 28)                                  ; B
(check-expect ((f11 2) 3) 17)                                  ; C
(check-expect (number? (f11 ((f11 2) 3))) false)               ; D is a function
(check-expect ((lambda (g) (g 3)) (f11 1)) 7)                  ; E

;; MC12: best-by: (X -> Num) (listof X) -> X  -> E
(define (best-by key lst)
  (foldr (lambda (x rsf) (cond [(> (key x) (key rsf)) x] [else rsf]))
         (first lst) (rest lst)))
(check-expect (best-by second (list (list 'a 3) (list 'b 7) (list 'c 5))) (list 'b 7))
(check-expect (best-by abs (list -9 4)) -9)

;; MC13: the base 0 is larger than every doubled element -> 0 -> B
(check-expect (foldr (lambda (x rsf) (max (* 2 x) rsf)) 0 (list -4 -1 -3)) 0)

;; MC14: only D fails to produce (list 4 16)
(check-expect (filter even? (map sqr (list 1 2 3 4 5))) (list 4 16))          ; A
(check-expect (map sqr (filter even? (list 1 2 3 4 5))) (list 4 16))          ; B
(check-expect (filter (lambda (x) (> x 3)) (map sqr (list 1 2 4))) (list 4 16)) ; C
(check-expect (map sqr (filter odd? (list 1 2 3 4 5))) (list 1 9 25))         ; D
(check-expect (build-list 2 (lambda (i) (sqr (* 2 (add1 i))))) (list 4 16))   ; E

;; MC15 is conceptual (L18 definition of stable). Option C is false: < and <=
;; give different results on ties.
(check-expect (sort (list (list 'a 1) (list 'b 1)) (lambda (p q) (< (second p) (second q))))
              (list (list 'a 1) (list 'b 1)))
(check-expect (sort (list (list 'a 1) (list 'b 1)) (lambda (p q) (<= (second p) (second q))))
              (list (list 'b 1) (list 'a 1)))

;; MC16: 3 paths from P to T; the longest has 3 edges -> B
(define g16 '((P (Q R)) (Q (S)) (R (S T)) (S (T)) (T ())))
(define (nbrs16 v g)
  (cond [(empty? g) empty]
        [(symbol=? v (first (first g))) (second (first g))]
        [else (nbrs16 v (rest g))]))
;; all-paths: every path from u to dest in a DAG
(define (all-paths u dest g)
  (cond [(symbol=? u dest) (list (list dest))]
        [else (foldr append empty
                     (map (lambda (w) (map (lambda (p) (cons u p)) (all-paths w dest g)))
                          (nbrs16 u g)))]))
(check-expect (all-paths 'P 'T g16) '((P Q S T) (P R S T) (P R T)))
(check-expect (foldr max 0 (map (lambda (p) (sub1 (length p))) (all-paths 'P 'T g16))) 3)
(check-expect (nbrs16 'Z g16) empty)

;; MC17: skip-next -> (2 4 6 8); keep-next -> (2 6) -> E
(define (keep-next lst)
  (cond [(empty? lst) empty]
        [else (cons (first lst) (skip-next (rest lst)))]))
(define (skip-next lst)
  (cond [(empty? lst) empty]
        [else (keep-next (rest lst))]))
(check-expect (skip-next (list 1 2 3 4 5 6 7 8)) (list 2 4 6 8))
(check-expect (keep-next (skip-next (list 1 2 3 4 5 6 7 8))) (list 2 6))

;; MC18: (collatz-list 6) -> C
(define (collatz-list n)
  (cons n (cond [(= n 1) empty]
                [(even? n) (collatz-list (/ n 2))]
                [else (collatz-list (+ 1 (* 3 n)))])))
(check-expect (collatz-list 6) (list 6 3 10 5 16 8 4 2 1))

;; MC19: only D gives heads/tails with probability 1/2 each.
;; Deterministic facts behind the distractors:
(check-expect (filter (lambda (r) (= r 2)) (build-list 200 (lambda (i) (random 2))))
              empty)                                      ; A: (random 2) is never 2
(check-expect (filter (lambda (r) (not (= r 0))) (build-list 200 (lambda (i) (random 1))))
              empty)                                      ; B: (random 1) is always 0
(define (flip-e x) (cond [(= (random 2) 0) 'heads] [(= (random 2) 1) 'tails] [else 'edge]))
(check-expect (empty? (filter (lambda (s) (symbol=? s 'edge)) (build-list 300 flip-e)))
              false)                                      ; E: 'edge happens (p = 1/4)
(define (flip-d x) (cond [(= (random 2) 1) 'heads] [else 'tails]))
(check-expect (filter (lambda (s) (not (or (symbol=? s 'heads) (symbol=? s 'tails))))
                      (build-list 300 flip-d))
              empty)                                      ; D: only heads/tails

;; MC20: Nat tape helpers (L23). Popping undoes the last push -> A
(define (push value tape) (+ (* 2 tape) value))
(define (pop tape) (quotient tape 2))
(define (front tape) (remainder tape 2))
(check-expect (pop (push 0 (push 1 (pop 13)))) 13)        ; A
(check-expect (push 0 (push 1 (pop 13))) 26)              ; C forgets the last pop
(check-expect (pop (push 1 (push 1 (pop 13)))) 13)        ; any pushed digit is popped off again
(check-expect (front 26) 0)

;; MC21: history (L22). MC22: the halting problem (L23). Conceptual.

;; MC23: count-up-from (L10)
(define (count-up-from from n)
  (cond [(zero? n) empty]
        [else (cons from (count-up-from (add1 from) (sub1 n)))]))
(check-expect (count-up-from 3 4) (list 3 4 5 6))
(check-expect (length (count-up-from 100 50)) 50)

;;
;; Q2  Stepping (final values)
;;
(define f2a
  (lambda (x k)
    (+ x (local [(define y (* x k))]
           (- y 1)))))
(check-expect (f2a 5 2) 14)
(check-expect ((lambda (x y z) (+ (* x y) (- z x))) 4 (+ 1 2) (* 2 5)) 18)
(define p 6)
(check-expect (or (and (> p 5) (even? (- p 1))) (< p 10) (/ p 0)) true)

;;
;; Q3  BST of student IDs
;;
;; A StudentBST (SBST) is one of
;; * empty
;; * (list Nat Str SBST SBST)     ; ID, name, left subtree, right subtree
;; Requires: the ID of a node is > every ID in its left subtree
;;           and < every ID in its right subtree
(define (mk-snode id name left right) (list id name left right))
(define (get-id t) (first t))
(define (get-name t) (second t))
(define (s-left t) (third t))
(define (s-right t) (third (rest t)))

(define roster
  (mk-snode 2050 "Mia"
            (mk-snode 1020 "Ola"
                      (mk-snode 1003 "Ari" empty empty)
                      (mk-snode 1500 "Bea" empty empty))
            (mk-snode 3300 "Kai"
                      empty
                      (mk-snode 4120 "Zed" (mk-snode 3900 "Lu" empty empty) empty))))

;; (a) id-lookup: Nat SBST -> (anyof Str false)
;; (b)
(define (id-lookup id t)
  (cond [(empty? t) false]
        [(= id (get-id t)) (get-name t)]
        [(< id (get-id t)) (id-lookup id (s-left t))]
        [else (id-lookup id (s-right t))]))
(check-expect (id-lookup 1500 roster) "Bea")
(check-expect (id-lookup 3900 roster) "Lu")
(check-expect (id-lookup 2050 roster) "Mia")
(check-expect (id-lookup 2000 roster) false)
(check-expect (id-lookup 7 empty) false)

;; (c) ids-between: Nat Nat SBST -> (listof Nat)
(define (ids-between lo hi t)
  (cond [(empty? t) empty]
        [(< (get-id t) lo) (ids-between lo hi (s-right t))]
        [(> (get-id t) hi) (ids-between lo hi (s-left t))]
        [else (append (ids-between lo hi (s-left t))
                      (cons (get-id t) (ids-between lo hi (s-right t))))]))
(check-expect (ids-between 1010 3900 roster) (list 1020 1500 2050 3300 3900))
(check-expect (ids-between 0 9999 roster) (list 1003 1020 1500 2050 3300 3900 4120))
(check-expect (ids-between 2100 3200 roster) empty)
(check-expect (ids-between 4000 5000 roster) (list 4120))
(check-expect (ids-between 1003 1003 roster) (list 1003))
(check-expect (ids-between 1 2 empty) empty)

;;
;; Q4  General trees
;;
;; An NTree is one of * Num * (cons NTree (listof NTree))

;; (a) nt-same?: NTree NTree -> Bool   (mutual recursion version)
(define (nt-same? a b)
  (cond [(and (number? a) (number? b)) (= a b)]
        [(or (number? a) (number? b)) false]
        [else (list-same? a b)]))
;; list-same?: (listof NTree) (listof NTree) -> Bool
(define (list-same? la lb)
  (cond [(and (empty? la) (empty? lb)) true]
        [(or (empty? la) (empty? lb)) false]
        [else (and (nt-same? (first la) (first lb))
                   (list-same? (rest la) (rest lb)))]))
(check-expect (nt-same? 4 4) true)
(check-expect (nt-same? 4 5) false)
(check-expect (nt-same? 4 (list 4)) false)
(check-expect (nt-same? (list 4) 4) false)
(check-expect (nt-same? (list 1 (list 2 3)) (list 1 (list 2 3))) true)
(check-expect (nt-same? (list 1 (list 2 3)) (list 1 2 3)) false)
(check-expect (nt-same? (list 1 2) (list 1 2 3)) false)
(check-expect (nt-same? (list 1 2 3) (list 1 2)) false)
(check-expect (nt-same? (list 6 (list 8 9) 4) (list 6 (list 8 7) 4)) false)

;; (a) alternative with abstract list functions
(define (nt-same?/alf a b)
  (cond [(and (number? a) (number? b)) (= a b)]
        [(or (number? a) (number? b)) false]
        [else (and (= (length a) (length b))
                   (foldr (lambda (x rsf) (and x rsf)) true (map nt-same?/alf a b)))]))
(check-expect (nt-same?/alf (list 1 (list 2 3)) (list 1 (list 2 3))) true)
(check-expect (nt-same?/alf (list 1 (list 2 3)) (list 1 2 3)) false)
(check-expect (nt-same?/alf (list 1 2) (list 1 2 3)) false)
(check-expect (nt-same?/alf 4 (list 4)) false)
(check-expect (nt-same?/alf 4 5) false)

;; (b) Which values are AExps?  AExp is * Num * (cons (anyof '+ '*) (listof AExp))
(define (aexp? x)
  (cond [(number? x) true]
        [(not (cons? x)) false]
        [(and (symbol? (first x))
              (or (symbol=? (first x) '+) (symbol=? (first x) '*)))
         (aexp-list? (rest x))]
        [else false]))
(define (aexp-list? lst)
  (cond [(empty? lst) true]
        [else (and (aexp? (first lst)) (aexp-list? (rest lst)))]))
(check-expect (aexp? -7/2) true)                                   ; (i)   valid
(check-expect (aexp? (list '* (list '+) 5)) true)                  ; (ii)  valid
(check-expect (aexp? (list 2 '+ 3)) false)                         ; (iii) invalid
(check-expect (aexp? (list '+ 1 (list 2 3))) false)                ; (iv)  invalid
(check-expect (aexp? empty) false)                                 ; (v)   invalid
(check-expect (aexp? (list '- 4 1)) false)
(check-expect (aexp? 'x) false)

;; (c) aexp-depth: AExp -> Nat   (mutual recursion, no ALFs)
(define (aexp-depth exp)
  (cond [(number? exp) 0]
        [else (add1 (args-depth (rest exp)))]))
;; args-depth: (listof AExp) -> Nat
(define (args-depth loe)
  (cond [(empty? loe) 0]
        [else (max (aexp-depth (first loe)) (args-depth (rest loe)))]))
(check-expect (aexp-depth 5) 0)
(check-expect (aexp-depth (list '+)) 1)
(check-expect (aexp-depth (list '* 2 3)) 1)
(check-expect (aexp-depth (list '+ 1 (list '* 2 (list '+)) 3)) 3)
(check-expect (aexp-depth (list '* (list '+ 1 (list '* 2)) (list '+))) 3)

;;
;; Q5  Abstract list functions (no explicit recursion, no named helpers)
;;
;; (a)
(define (sum-sq lon)
  (foldr (lambda (x rsf) (+ (sqr x) rsf)) 0 lon))
(check-expect (sum-sq (list 1 2 3)) 14)
(check-expect (sum-sq (list -4)) 16)
(check-expect (sum-sq empty) 0)

;; (b) letter-grades: (listof Nat) -> (listof Sym)
(define (letter-grades marks)
  (map (lambda (m) (cond [(>= m 80) 'A]
                         [(>= m 70) 'B]
                         [(>= m 60) 'C]
                         [(>= m 50) 'D]
                         [else 'F]))
       marks))
(check-expect (letter-grades (list 85 70 49 63 50)) (list 'A 'B 'F 'C 'D))
(check-expect (letter-grades (list 80 79 69 59 0)) (list 'A 'B 'C 'D 'F))
(check-expect (letter-grades empty) empty)

;; A Student is a (list Str (listof Nat))   ; name, marks on each assessment
(define section (list (list "Ana" (list 72 55 90))
                      (list "Bo" (list 88 47))
                      (list "Cy" empty)))
;; (c) any-failing?: (listof Student) -> Bool
(define (any-failing? los)
  (not (empty? (filter (lambda (s)
                         (not (empty? (filter (lambda (m) (< m 50)) (second s)))))
                       los))))
(check-expect (any-failing? section) true)
(check-expect (any-failing? (list (list "Cy" (list 50 51)) (list "Di" empty))) false)
(check-expect (any-failing? empty) false)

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
(define g6 '((S (A B C)) (A (D)) (B (D E)) (C (T)) (D ()) (E ()) (T ())))
;; (a) origins tried in order: S A D B D E C T
(check-expect (find-path 'S 'T g6) '(S C T))
;; the order of find-path origins, computed by mirroring find-path's search
(define (visit-order orig dest g)
  (cond [(symbol=? orig dest) (list orig)]
        [else (cons orig (visit-order/list (neighbours orig g) dest g))]))
(define (visit-order/list nbrs dest g)
  (cond [(empty? nbrs) empty]
        [(empty? (find-path (first nbrs) dest g))
         (append (visit-order (first nbrs) dest g)
                 (visit-order/list (rest nbrs) dest g))]
        [else (visit-order (first nbrs) dest g)]))
(check-expect (visit-order 'S 'T g6) '(S A D B D E C T))
(check-expect (find-path 'B 'T g6) empty)
(check-expect (find-path 'S 'E g6) '(S B E))

;; (b) reverse-graph: Graph -> Graph    (no explicit recursion)
(define (reverse-graph g)
  (map (lambda (entry)
         (list (first entry)
               (map first
                    (filter (lambda (e)
                              (not (empty? (filter (lambda (w) (symbol=? w (first entry)))
                                                   (second e)))))
                            g))))
       g))
(check-expect (reverse-graph g6)
              '((S ()) (A (S)) (B (S)) (C (S)) (D (A B)) (E (B)) (T (C))))
(check-expect (reverse-graph '((X (Y Z)) (Y (Z)) (Z ()))) '((X ()) (Y (X)) (Z (X Y))))
(check-expect (reverse-graph '((A (B)) (B (A)))) '((A (B)) (B (A))))
(check-expect (reverse-graph empty) empty)

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) positions: Char Str -> (listof Nat)
;; (b)
(define (positions c str)
  (local [;; pos/acc: (listof Char) Nat -> (listof Nat)
          ;; i is the index of (first loc) in the original string
          (define (pos/acc loc i)
            (cond [(empty? loc) empty]
                  [(char=? (first loc) c) (cons i (pos/acc (rest loc) (add1 i)))]
                  [else (pos/acc (rest loc) (add1 i))]))]
    (pos/acc (string->list str) 0)))
(check-expect (positions #\s "mississippi") (list 2 3 5 6))
(check-expect (positions #\z "pizza") (list 2 3))
(check-expect (positions #\a "") empty)
(check-expect (positions #\q "abc") empty)
(check-expect (positions #\space " a b ") (list 0 2 4))
(check-expect (positions #\x "x") (list 0))

;;
;; Q8  Two lists in lockstep
;;
;; (a) first-mismatch: (listof Num) (listof Num) -> (anyof Nat false)
;;     Requires: lst1 and lst2 have the same length
;; (b) no accumulator, no helper function
(define (first-mismatch lst1 lst2)
  (cond [(empty? lst1) false]
        [(not (= (first lst1) (first lst2))) 0]
        [else (local [(define r (first-mismatch (rest lst1) (rest lst2)))]
                (cond [(number? r) (add1 r)]
                      [else false]))]))
(check-expect (first-mismatch (list 3 1 4 1) (list 3 1 5 1)) 2)
(check-expect (first-mismatch (list 2 7) (list 2 7)) false)
(check-expect (first-mismatch empty empty) false)
(check-expect (first-mismatch (list 9 1) (list 8 1)) 0)
(check-expect (first-mismatch (list 1 2 3 4) (list 1 2 3 5)) 3)

;;
;; Q9  Sorting and producing functions
;;
;; (a) median: (listof Num) -> Num     Requires: lon has odd length
(define (median lon)
  (local [(define sorted (sort lon <))
          (define n (length lon))
          (define pairs (map list (build-list n (lambda (i) i)) sorted))]
    (second (first (filter (lambda (p) (= (first p) (quotient n 2))) pairs)))))
(check-expect (median (list 7 1 9 3 5)) 5)
(check-expect (median (list 4 4 1)) 4)
(check-expect (median (list 42)) 42)
(check-expect (median (list 10 -2 3 8 8 0 1)) 3)

;; (b) make-grader: (listof (list Nat Sym)) Sym -> (Nat -> Sym)
;;     cutoffs may be in any order; cutoff values are distinct
(define (make-grader cutoffs default)
  (lambda (score)
    (second (foldr (lambda (c best)
                     (cond [(and (>= score (first c)) (> (first c) (first best))) c]
                           [else best]))
                   (list -1 default)
                   cutoffs))))
(define medals (list (list 75 'silver) (list 90 'gold) (list 60 'bronze)))
(define medal (make-grader medals 'none))
(check-expect (medal 93) 'gold)
(check-expect (medal 90) 'gold)
(check-expect (medal 75) 'silver)
(check-expect (medal 74) 'bronze)
(check-expect (medal 60) 'bronze)
(check-expect (medal 59) 'none)
(check-expect ((make-grader empty 'x) 50) 'x)
(check-expect (map medal (list 95 61 12)) (list 'gold 'bronze 'none))

;; (b) alternative: filter the cutoffs that were met, sort them, take the best
(define (make-grader/v2 cutoffs default)
  (lambda (score)
    (local [(define met (filter (lambda (c) (<= (first c) score)) cutoffs))]
      (cond [(empty? met) default]
            [else (second (first (sort met (lambda (a b) (> (first a) (first b))))))]))))
(define medal2 (make-grader/v2 medals 'none))
(check-expect (map medal2 (list 93 75 74 59)) (list 'gold 'silver 'bronze 'none))
