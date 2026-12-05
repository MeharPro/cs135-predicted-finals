#lang htdp/isl+
;; ***************************************************
;; CS 135 Fall 2026 -- PREDICTED Final Exam, Version 7 (write on Wed Dec 9)
;; Solution code. Language: Intermediate Student with lambda
;; Every written answer and every computable MC answer is checked below.
;; Run in DrRacket: all tests should pass.
;; ***************************************************

;;
;; Q1  Multiple choice: computable answers
;; Key: 1C 2B 3D 4A 5E 6B 7C 8B 9A 10D 11A 12E 13D 14B 15C 16E 17D 18C 19B 20E 21A 22D 23A
;;

;; MC1: only C is a valid single step
(define w 0)
(check-expect (and true false (/ 1 w)) false)       ; C: short-circuit, (/ 1 w) never runs
(check-error (and (/ 1 w) false))                   ; E: and goes left to right -> error
(check-expect (or (< w 1) true) true)               ; D: value is true, but (< w 1) comes first

;; MC2: conceptual (L01/L17: Nat is a subtype of Int, which is a subtype of Rat).

;; MC3: only D is false
(check-expect (cons? (list empty)) true)                     ; A
(check-expect (empty? (first (list empty 1))) true)          ; B
(check-expect (list? (rest (list 'a))) true)                 ; C
(check-expect (cons? (rest (list 'a))) false)                ; D
(check-expect (and (list? empty) (not (cons? empty))) true)  ; E

;; MC4: the step counts in the table come from these formulas
(check-expect (build-list 5 (lambda (i) (+ (* 7 (add1 i)) 2)))
              (list 9 16 23 30 37))                          ; p: 7n + 2, linear
(check-expect (build-list 5 (lambda (i) (+ (* 5 (sqr (add1 i))) (* 3 (add1 i)) 4)))
              (list 12 30 58 96 144))                        ; q: 5n^2 + 3n + 4, quadratic
(check-expect (build-list 5 (lambda (i) (- (* 9 (expt 2 i)) 3)))
              (list 6 15 33 69 141))                         ; r: 9 * 2^(n-1) - 3, exponential

;; MC5: p recurs on one list, q in lockstep, r like merge -> E
(define (mc5-p a b)
  (cond [(empty? a) b]
        [else (cons (first a) (mc5-p (rest a) b))]))
(define (mc5-q a b)
  (cond [(or (empty? a) (empty? b)) empty]
        [else (cons (* (first a) (first b)) (mc5-q (rest a) (rest b)))]))
(define (mc5-r a b)
  (cond [(empty? a) (length b)]
        [(empty? b) (length a)]
        [(< (first a) (first b)) (add1 (mc5-r (rest a) b))]
        [else (add1 (mc5-r a (rest b)))]))
(check-expect (mc5-p (list 1 2) (list 3)) (list 1 2 3))
(check-expect (mc5-q (list 1 2 3) (list 4 5)) (list 4 10))
(check-expect (mc5-r (list 1 4) (list 2 3 9)) 5)
(check-expect (mc5-r empty (list 2 3)) 2)
(check-expect (mc5-r (list 7) empty) 1)

;; MC6: s a y space " h i "  -> 8 characters -> B
(check-expect (length (string->list "say \"hi\"")) 8)

;; Binary trees (L13)
(define (mk-node label left right) (list label left right))
(define (get-label bt) (first bt))
(define (get-left bt) (second bt))
(define (get-right bt) (third bt))
;; MC7: a BT with n nodes has n + 1 empty subtrees -> C
(define (count-nodes bt)
  (cond [(empty? bt) 0]
        [else (+ 1 (count-nodes (get-left bt)) (count-nodes (get-right bt)))]))
(define (count-empties bt)
  (cond [(empty? bt) 1]
        [else (+ (count-empties (get-left bt)) (count-empties (get-right bt)))]))
(define mc7-t (mk-node 4 (mk-node 2 empty (mk-node 3 empty empty))
                       (mk-node 9 (mk-node 7 empty empty) (mk-node 12 empty empty))))
(define mc7-line (mk-node 1 empty (mk-node 2 empty (mk-node 3 empty empty))))
(check-expect (count-nodes mc7-t) 6)
(check-expect (count-empties mc7-t) 7)
(check-expect (count-empties mc7-line) (add1 (count-nodes mc7-line)))
(check-expect (count-empties empty) 1)

;; MC8: conceptual (L15: empty / (cons Atom ...) / (cons (listof Any) ...)).

;; MC9: two alpha-conversions give s_0 and s_1; the value is 15
(define (sq-plus x) (local [(define s (* x x))] (+ s 1)))
(check-expect (+ (sq-plus 2) (sq-plus 3)) 15)

;; MC10: the parameter k is captured as 5; the global k is a different name -> 105
(define (make-f k) (lambda (x) (+ x k)))
(define mc10-k 100)          ; the exam calls this global k
(define f5 (make-f 5))
(check-expect (f5 mc10-k) 105)

;; MC11
(define (make-above t) (lambda (x) (> x t)))
(check-expect (filter (make-above 3) (list 5 1 3 8 2)) (list 5 8))

;; MC12: X = Str, Y = (listof Char)
(check-expect (map string->list (list "ab" "c")) (list (list #\a #\b) (list #\c)))

;; MC13: only D equals length for every list
(define lst13 (list 5 7 9))
(check-expect (foldr (lambda (x y) (+ x 1)) 0 lst13) 6)      ; A
(check-expect (foldr (lambda (x y) (+ 1 y)) 1 lst13) 4)      ; B
(check-expect (foldl (lambda (x y) (+ 1 x)) 0 lst13) 10)     ; C
(check-expect (foldr (lambda (x y) (+ 1 y)) 0 lst13) 3)      ; D
(check-expect (foldr (lambda (x y) (+ 1 y)) 0 (list 'a "b" empty)) 3)
(check-expect (foldr + 0 lst13) 21)                          ; E

;; MC14: five elements (each is itself a list)
(check-expect (length (build-list 5 (lambda (i) (build-list i add1)))) 5)
(check-expect (build-list 3 (lambda (i) (build-list i add1))) (list empty (list 1) (list 1 2)))

;; MC15: only the strict < makes equal marks "equal" in L18's sense
;; (false in both orders), so stability keeps them in their original order -> C
(define L15 (list (list 'a 2) (list 'b 1) (list 'c 2) (list 'd 1)))
(check-expect (sort L15 (lambda (p q) (< (second p) (second q))))
              (list (list 'b 1) (list 'd 1) (list 'a 2) (list 'c 2)))
(define cmp15-a (lambda (p q) (<= (second p) (second q))))
(define cmp15-b (lambda (p q) (not (> (second p) (second q)))))
(define cmp15-c (lambda (p q) (< (second p) (second q))))
(define cmp15-d (lambda (p q) (= (second p) (second q))))
(define cmp15-e (lambda (p q) (or (< (second p) (second q)) (= (second p) (second q)))))
;; on two records with the same mark (a 2) and (c 2):
(check-expect (list (cmp15-c (list 'a 2) (list 'c 2)) (cmp15-c (list 'c 2) (list 'a 2)))
              (list false false))                      ; C: "equal" -> order kept
(check-expect (list (cmp15-a (list 'a 2) (list 'c 2)) (cmp15-a (list 'c 2) (list 'a 2)))
              (list true true))                        ; A: not "equal"
(check-expect (list (cmp15-b (list 'a 2) (list 'c 2)) (cmp15-b (list 'c 2) (list 'a 2)))
              (list true true))                        ; B behaves like <=
(check-expect (list (cmp15-e (list 'a 2) (list 'c 2)) (cmp15-e (list 'c 2) (list 'a 2)))
              (list true true))                        ; E behaves like <=
(check-expect (cmp15-d (list 'b 1) (list 'a 2)) false) ; D: not an ordering
(check-expect (cmp15-d (list 'a 2) (list 'c 2)) true)

;; Graphs (L20)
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

;; MC16: 5 diamonds; find-path D1 -> Z explores every path, reaching Y 2^5 = 32 times -> E
(define diamonds5
  '((D1 (A1 B1)) (A1 (D2)) (B1 (D2)) (D2 (A2 B2)) (A2 (D3)) (B2 (D3))
    (D3 (A3 B3)) (A3 (D4)) (B3 (D4)) (D4 (A4 B4)) (A4 (D5)) (B4 (D5))
    (D5 (A5 B5)) (A5 (Y)) (B5 (Y)) (Y ()) (Z ())))
;; times find-path is applied with origin target, while searching for an
;; unreachable destination from orig (every path is explored)
(define (times-reached orig target g)
  (cond [(symbol=? orig target) 1]
        [else (foldr + 0 (map (lambda (w) (times-reached w target g))
                              (neighbours orig g)))]))
(check-expect (length diamonds5) 17)                 ; 3d + 2 nodes
(check-expect (find-path 'D1 'Z diamonds5) empty)
(check-expect (times-reached 'D1 'Y diamonds5) 32)

;; MC17: sieve/helper with too small a limit keeps 9 -> D
(define (remove-multiples n lst)
  (cond [(empty? lst) empty]
        [(zero? (remainder (first lst) n)) (remove-multiples n (rest lst))]
        [else (cons (first lst) (remove-multiples n (rest lst)))]))
(define (sieve/helper limit remaining)
  (cond [(empty? remaining) empty]
        [(> (first remaining) limit) remaining]
        [else (cons (first remaining)
                    (sieve/helper limit (remove-multiples (first remaining)
                                                          (rest remaining))))]))
(check-expect (sieve/helper 2 (list 2 3 4 5 6 7 8 9 10 11 12)) (list 2 3 5 7 9 11))
(check-expect (sieve/helper (sqrt 12) (list 2 3 4 5 6 7 8 9 10 11 12)) (list 2 3 5 7 11))
(check-expect (sieve/helper 5 empty) empty)

;; MC18: Euclid (L14); the second argument shrinks after at most one swap
(define (euclid n m)
  (cond [(zero? m) n]
        [else (euclid m (remainder n m))]))
(check-expect (euclid 100 85) 5)
(check-expect (euclid 6 10) 2)

;; MC19: simulate counts the walks that returned (a Nat from 0 to m)
(define (random-move location)
  (local [(define move (random 4))
          (define x (first location))
          (define y (second location))]
    (cond [(zero? move) (list x (add1 y))]
          [(= 1 move) (list x (sub1 y))]
          [(= 2 move) (list (add1 x) y)]
          [else (list (sub1 x) y)])))
(define (random-moves n current)
  (cond [(zero? n) false]
        [else (local [(define new (random-move current))]
                (cond [(and (zero? (first new)) (zero? (second new))) true]
                      [else (random-moves (sub1 n) new)]))]))
(define (simulate m n)
  (foldr (lambda (x y) (+ y (cond [(random-moves n (list 0 0)) 1] [else 0])))
         0
         (build-list m (lambda (n) n))))
(check-expect (local [(define s (simulate 40 20))] (and (<= 0 s) (<= s 40))) true)
(check-expect (simulate 25 0) 0)
(check-expect (random-moves 0 (list 0 0)) false)

;; MC20: one move to the left on a list tape (L23) -> E
(define (push value tape) (cons value tape))
(define (pop tape)
  (cond [(empty? tape) empty] [else (rest tape)]))
(define (front tape)
  (cond [(empty? tape) 0] [else (first tape)]))
(define mc20-action (list 'C 0 'left))
(check-expect (list (pop (list 1 0)) (front (list 1 0)) (push (second mc20-action) empty))
              (list (list 0) 1 (list 0)))                 ; E
;; The whole L23 simulator, to check the clause in context: BB(2) halts after 6 steps.
(define machine2
  (list (list (list 'A 0) (list 'B 1 'right))
        (list (list 'A 1) (list 'B 1 'left))
        (list (list 'B 0) (list 'A 1 'left))
        (list (list 'B 1) (list 'halt 1 'right))))
(define (match? entry state value)
  (and (symbol=? state (first (first entry))) (= value (second (first entry)))))
(define (transition machine state value)
  (cond [(match? (first machine) state value) (second (first machine))]
        [else (transition (rest machine) state value)]))
(define (turing machine state left head right steps)
  (cond [(symbol=? 'halt state) steps]
        [else (local [(define action (transition machine state head))]
                (cond [(symbol=? 'right (third action))
                       (turing machine (first action) (push (second action) left)
                               (front right) (pop right) (add1 steps))]
                      [(symbol=? 'left (third action))
                       (turing machine (first action) (pop left) (front left)
                               (push (second action) right) (add1 steps))]))]))
(check-expect (turing machine2 'A empty 0 empty 0) 6)

;; MC21: history (L22). MC22: Church-Turing thesis (L23). Conceptual.

;; MC23: base value matters -> A
(define (fa n) (cond [(zero? n) 0] [else (* n (fa (sub1 n)))]))
(define (fb n) (cond [(zero? n) 1] [else (* n (fb (sub1 n)))]))
(define (fc n) (cond [(= n 1) 1] [else (* n (fc (sub1 n)))]))
(check-expect (fa 5) 0)
(check-expect (fb 5) 120)
(check-expect (fb 0) 1)
(check-expect (fc 5) 120)
;; (fc 0) recurs on -1, -2, ... forever: it cannot be tested.

;;
;; Q2  Stepping (final values)
;;
(define (g2a n)
  (cond [(> n 5) (* n n)]
        [else (local [(define d (- 6 n))]
                (* d n))]))
(check-expect (g2a 2) 8)
(check-expect (g2a 7) 49)
(check-expect ((lambda (n f) (build-list n f)) (+ 1 2) (lambda (i) (* i i))) (list 0 1 4))
(define k 4)
(check-expect (cond [(not (or (odd? k) (> k 3))) 'a]
                    [(and (not (odd? k)) (not (> k 5))) 'b]
                    [else 'c])
              'b)

;;
;; Q3  Binary trees
;;
(define t7 (mk-node 4
                    (mk-node 9 (mk-node 1 empty empty) empty)
                    (mk-node 6
                             (mk-node 12 empty empty)
                             (mk-node 3 (mk-node 8 empty empty) empty))))

;; (b) bt-map: (X -> Y) BT -> BT
(define (bt-map f t)
  (cond [(empty? t) empty]
        [else (mk-node (f (get-label t))
                       (bt-map f (get-left t))
                       (bt-map f (get-right t)))]))
(check-expect (bt-map add1 empty) empty)
(check-expect (bt-map add1 (mk-node 4 (mk-node 9 empty empty) empty))
              (mk-node 5 (mk-node 10 empty empty) empty))
(check-expect (bt-map (lambda (x) (> x 5)) (mk-node 4 empty (mk-node 9 empty empty)))
              (list false empty (list true empty empty)))

;; (c) bt-count-if: (X -> Bool) BT -> Nat
(define (bt-count-if pred? t)
  (cond [(empty? t) 0]
        [(pred? (get-label t))
         (+ 1 (bt-count-if pred? (get-left t)) (bt-count-if pred? (get-right t)))]
        [else (+ (bt-count-if pred? (get-left t)) (bt-count-if pred? (get-right t)))]))
(check-expect (bt-count-if even? t7) 4)
(check-expect (bt-count-if odd? t7) 3)
(check-expect (bt-count-if even? empty) 0)

;; (a) value: squares are 16 81 1 36 144 9 64; three are > 40
(check-expect (bt-count-if (lambda (x) (> x 40)) (bt-map sqr t7)) 3)

;;
;; Q4  General trees
;;
;; An NTree is one of * Num * (cons NTree (listof NTree))
;; (a) nt-longest-list: NTree -> Nat   (mutual recursion version)
(define (nt-longest-list nt)
  (cond [(number? nt) 0]
        [else (max (length nt) (longest/list nt))]))
;; longest/list: (listof NTree) -> Nat
(define (longest/list lont)
  (cond [(empty? lont) 0]
        [else (max (nt-longest-list (first lont)) (longest/list (rest lont)))]))
(check-expect (nt-longest-list 7) 0)
(check-expect (nt-longest-list (list 1 2 3)) 3)
(define nt4 (list 6 (list 8 9 3 1 5) (list 1 (list 5 2) 7) 4))
(check-expect (nt-longest-list nt4) 5)
(check-expect (nt-longest-list (list (list 1 2) (list (list 3 4 5)))) 3)
(check-expect (nt-longest-list (list 1 2 3 4 (list 5))) 5)

;; (a) alternative with abstract list functions
(define (nt-longest-list/alf nt)
  (cond [(number? nt) 0]
        [else (max (length nt) (foldr max 0 (map nt-longest-list/alf nt)))]))
(check-expect (nt-longest-list/alf (list 6 (list 8 9 3 1 5) (list 1 (list 5 2) 7) 4)) 5)
(check-expect (nt-longest-list/alf 7) 0)

;; (b) eval / apply-exp from lecture
(define (eval exp)
  (cond [(number? exp) exp]
        [else (apply-exp (first exp) (rest exp))]))
(define (apply-exp op el)
  (cond [(empty? el) (cond [(symbol=? '+ op) 0]
                           [(symbol=? '* op) 1])]
        [(symbol=? '+ op) (+ (eval (first el)) (apply-exp op (rest el)))]
        [(symbol=? '* op) (* (eval (first el)) (apply-exp op (rest el)))]))
(check-expect (eval (list '+ 4 (list '* 2 3))) 10)
;; the six apply-exp applications, in order, and their values:
(check-expect (apply-exp '+ (list 4 (list '* 2 3))) 10)    ; 1st
(check-expect (apply-exp '+ (list (list '* 2 3))) 6)       ; 2nd
(check-expect (apply-exp '* (list 2 3)) 6)                 ; 3rd
(check-expect (apply-exp '* (list 3)) 3)                   ; 4th
(check-expect (apply-exp '* empty) 1)                      ; 5th
(check-expect (apply-exp '+ empty) 0)                      ; 6th

;; (c) An MAExp is one of
;; * Num
;; * (cons (anyof '+ '* 'max) (listof MAExp))
;; Requires: every 'max has at least one argument
;; (In the exam answer these are named eval and apply-exp; here they are
;;  meval and mapply-exp so that they can live next to (b).)
;; meval: MAExp -> Num
(define (meval exp)
  (cond [(number? exp) exp]
        [else (mapply-exp (first exp) (rest exp))]))
;; mapply-exp: (anyof '+ '* 'max) (listof MAExp) -> Num
(define (mapply-exp op el)
  (cond [(symbol=? op 'max)
         (cond [(empty? (rest el)) (meval (first el))]
               [else (max (meval (first el)) (mapply-exp op (rest el)))])]
        [(empty? el) (cond [(symbol=? op '+) 0]
                           [else 1])]
        [(symbol=? op '+) (+ (meval (first el)) (mapply-exp op (rest el)))]
        [else (* (meval (first el)) (mapply-exp op (rest el)))]))
(check-expect (meval 6) 6)
(check-expect (meval (list 'max 3 (list '+ 4 5) (list '* 2 2))) 9)
(check-expect (meval (list '+ (list 'max 7) (list '*))) 8)
(check-expect (meval (list '* (list 'max -2 -5) (list '+))) 0)
(check-expect (meval (list 'max (list 'max 1 2) 0)) 2)
(check-expect (meval (list '+ 1 2 (list '* 3 4))) 15)

;;
;; Q5  Abstract list functions (no explicit recursion, no named helpers)
;;
;; (a)
(define (alternating n)
  (build-list n (lambda (i) (cond [(even? i) 1] [else -1]))))
(check-expect (alternating 5) (list 1 -1 1 -1 1))
(check-expect (alternating 0) empty)

;; (b) join-words: (listof Str) -> Str    Requires: no word is ""
(define (join-words words)
  (foldr (lambda (w rsf) (cond [(string=? rsf "") w]
                               [else (string-append w " " rsf)]))
         "" words))
(check-expect (join-words (list "to" "be" "or")) "to be or")
(check-expect (join-words (list "hi")) "hi")
(check-expect (join-words empty) "")

;; (c) count-char: Char Str -> Nat
(define (count-char c str)
  (length (filter (lambda (ch) (char=? ch c)) (string->list str))))
(check-expect (count-char #\s "mississippi") 4)
(check-expect (count-char #\z "pizza") 2)
(check-expect (count-char #\a "") 0)
(define (count-char/foldr c str)
  (foldr (lambda (ch rsf) (cond [(char=? ch c) (add1 rsf)] [else rsf]))
         0 (string->list str)))
(check-expect (count-char/foldr #\s "mississippi") 4)
(check-expect (count-char/foldr #\q "abc") 0)

;;
;; Q6  Directed graphs
;;
(define g7a '((A (B F)) (B (C)) (C (D E)) (D ()) (E (F)) (F ())))
;; (a)
(check-expect (find-path 'A 'F g7a) '(A B C E F))
(check-expect (find-path 'C 'F g7a) '(C E F))
(check-expect (find-path 'D 'F g7a) empty)

(define g7b '((A (B C)) (B (D E)) (C (E F)) (D ()) (E (A)) (F ())))
;; (b) two-step: Sym Graph -> (listof Sym)    (no explicit recursion)
(define (two-step v g)
  (foldr (lambda (w acc)
           (cond [(empty? (filter (lambda (x) (symbol=? x w)) acc)) (cons w acc)]
                 [else acc]))
         empty
         (foldr append empty (map (lambda (u) (neighbours u g)) (neighbours v g)))))
(check-expect (two-step 'A g7b) '(D E F))
(check-expect (two-step 'B g7b) '(A))
(check-expect (two-step 'C g7b) '(A))
(check-expect (two-step 'E g7b) '(B C))
(check-expect (two-step 'D g7b) empty)
(check-expect (two-step 'A '((A (B)) (B (A)))) '(A))

;;
;; Q7  Strings + accumulative recursion
;;
;; (a) balanced?: Str -> Bool
;; (b)
(define (balanced? str)
  (local [;; bal/acc: (listof Char) Nat -> Bool
          ;; depth = number of ( seen so far that are still open
          (define (bal/acc loc depth)
            (cond [(empty? loc) (zero? depth)]
                  [(char=? (first loc) #\() (bal/acc (rest loc) (add1 depth))]
                  [(char=? (first loc) #\))
                   (cond [(zero? depth) false]
                         [else (bal/acc (rest loc) (sub1 depth))])]
                  [else (bal/acc (rest loc) depth)]))]
    (bal/acc (string->list str) 0)))
(check-expect (balanced? "(a(b)c)") true)
(check-expect (balanced? "())(") false)
(check-expect (balanced? "") true)
(check-expect (balanced? "((") false)
(check-expect (balanced? ")(") false)
(check-expect (balanced? "x") true)
(check-expect (balanced? "()()") true)

;;
;; Q8  Recursion on two lists
;;
;; (a) count-matches: (listof Num) (listof Num) -> Nat
;; (b)
(define (count-matches lon1 lon2)
  (cond [(or (empty? lon1) (empty? lon2)) 0]
        [(= (first lon1) (first lon2)) (add1 (count-matches (rest lon1) (rest lon2)))]
        [else (count-matches (rest lon1) (rest lon2))]))
(check-expect (count-matches (list 1 2 3 4) (list 1 5 3)) 2)
(check-expect (count-matches (list 4 4) (list 4 4 4 4)) 2)
(check-expect (count-matches empty (list 1)) 0)
(check-expect (count-matches (list 1) empty) 0)
(check-expect (count-matches (list 1 2) (list 2 1)) 0)

;;
;; Q9  Sorting and producing functions
;;
;; (a) sort-by-sum: (listof (listof Num)) -> (listof (listof Num))
(define (sort-by-sum lol)
  (sort lol (lambda (a b) (< (foldr + 0 a) (foldr + 0 b)))))
(define lol9 (list (list 5 5) (list 1 2) (list 10) (list 3) (list 4 -1 7)))
(check-expect (sort-by-sum lol9)
              (list (list 1 2) (list 3) (list 5 5) (list 10) (list 4 -1 7)))
(check-expect (sort-by-sum (list empty (list -2))) (list (list -2) empty))
(check-expect (sort-by-sum empty) empty)

;; (b) iterate: (X -> X) Nat -> (X -> X)
(define (iterate f n)
  (cond [(zero? n) (lambda (x) x)]
        [else (lambda (x) (f ((iterate f (sub1 n)) x)))]))
(check-expect ((iterate add1 3) 10) 13)
(check-expect ((iterate (lambda (x) (* 2 x)) 4) 1) 16)
(check-expect ((iterate add1 0) 7) 7)
(check-expect ((iterate (lambda (s) (string-append s "!")) 2) "hi") "hi!!")

;; (b) alternative without explicit recursion
(define (iterate/alf f n)
  (lambda (x) (foldr (lambda (i acc) (f acc)) x (build-list n (lambda (i) i)))))
(check-expect ((iterate/alf add1 3) 10) 13)
(check-expect ((iterate/alf (lambda (x) (* 2 x)) 4) 1) 16)
(check-expect ((iterate/alf add1 0) 7) 7)
