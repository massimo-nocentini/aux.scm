
; P-99: Ninety-Nine Prolog Problems, by Werner Hett, solved with (aux kanren micro).
;
; The problems are those of https://www.ic.unicamp.br/~meidanis/courses/mc336/2009s2/prolog/problemas/,
; a copy of https://prof.ti.bfh.ch/hew1/informatik3/prolog/p-99/. Each problem is a test case that checks the
; relations against the page's examples (the graphs and trees of its pictures, the table p94.txt and the crossword
; files p99a.dat to p99d.dat, copied in `p99/`, included; where the page gives no answer, against an independent
; computation in plain Scheme) and answers a `doc` sexp: a comment, the original statement and how it has been
; mapped onto microKanren, followed by the source of the relations it uses. `(aux unittest)` renders that sexp in
; `testsuite-microkanren-p99-suite.html`.
;
; The vocabulary of the mapping, defined below the imports:
; - a Prolog predicate p/n is a relation `p°` made by `define-relation`; a clause is a line of `cond°`, a
;   conjunction is `fresh°`/`and°`, `=` is `=°` and `\=` (on terms that stay as they are) is `≠°`;
; - `X is E` is `(is° x (v ...) e)`, an arithmetic comparison is `(test° (v ...) e)`: both project the variables
;   `v ...`, which must be ground, as Prolog's `is/2` and `</2` want their arguments instantiated;
; - `\+ G` is `(not° g)` (negation as failure, a soft cut), `once(G)` is `(once° g)`;
; - `findall/3`, `bagof/3` and `setof/3` are `findall°`, `bagof°` and `setof°`, built over `groupby°`;
; - `msort/2`, `keysort/2` and `random/2` stay builtins, called inside `is°`;
; - the answers come as a stream with fair interleaving, not by depth-first backtracking: where the page shows
;   the solutions in backtracking order, the test compares them as a set.

(import
  scheme
  (chicken base) (chicken bitwise) (chicken sort) (chicken port) (chicken random) (chicken string) (chicken io)
  srfi-1 srfi-69
  (aux unittest) (aux base) (aux stream) (aux kanren micro)
  (only (aux kanren arith) build-num plus° prime°))

; the API ------------------------------------------------------------------------------------------------------

(define-syntax-rule (run* (q) g ...) (μkanren-run (q -1 #t) g ...))
(define-syntax-rule (run n (q) g ...) (μkanren-run (q n #t) g ...))
; the number of answers, without evaluating them into values, which costs more than finding them when they are many.
(define-syntax-rule (count* (q) g ...) (length (μkanren-run (q -1 #f) g ...)))

; Prolog's `X is E` and the arithmetic comparisons: the variables are projected, so they must be ground here.
(define-syntax-rule (is° x (v ...) e) (project° ((v v) ...) (=° x e)))
(define-syntax-rule (test° (v ...) e) (project° ((v v) ...) (if e ✓° ✗°)))

(define (not° g) (if° g ✗° ✓°))
(define (once° g) (take° 1 g))

; Prolog's standard order of terms, enough for the terms of these problems: booleans, numbers, symbols,
; strings, the empty list, then pairs, by their car first.
(define (term-rank t) (cond ((boolean? t) 0) ((number? t) 1) ((symbol? t) 2) ((string? t) 3) ((null? t) 4) (else 5)))
(define (term<? a b)
  (let ((ra (term-rank a)) (rb (term-rank b)))
    (cond
      ((< ra rb) #t)
      ((> ra rb) #f)
      ((boolean? a) (and a (not b)))
      ((number? a) (< a b))
      ((symbol? a) (string<? (symbol->string a) (symbol->string b)))
      ((string? a) (string<? a b))
      ((null? a) #f)
      ((pair? a) (or (term<? (car a) (car b)) (and (equal? (car a) (car b)) (term<? (cdr a) (cdr b)))))
      (else #f))))
(define (sort/terms l) (sort l term<?))
(define (sort-uniq l) (delete-duplicates (sort/terms l)))
(define (as-set l) (sort-uniq l))

; bagof/3 fails without solutions, findall/3 answers the empty list, setof/3 sorts and removes the duplicates.
(define-syntax-rule (bagof° t g xs) (groupby° (((xs* (λ (l) l)) t)) over () from g => (=° xs xs*)))
(define-syntax-rule (findall° t g xs) (fresh° (ys) (if° (bagof° t g ys) (=° xs ys) (null° xs))))
(define-syntax-rule (setof° t g xs) (fresh° (ys) (bagof° t g ys) (is° xs (ys) (sort-uniq ys))))

; the relations of the problems keep their source, which the doc of a case shows, and count their calls, which
; P38 takes for Prolog's logical inferences.
(define p99-sources (make-hash-table))
(define p99-inferences 0)
(define (tick° s) (set! p99-inferences (add1 p99-inferences)) (✓° s))
(define-syntax define-relation/p99
  (syntax-rules ()
    ((_ (name arg ...) g ...)
     (begin
       (define-relation (name arg ...) tick° g ...)
       (hash-table-set! p99-sources 'name '(define-relation (name arg ...) g ...))))))

(define (p99 problem statement comment mapping relations)
  `(doc (p (b "Comment. ") ,@comment)
        (cite/quote ,(string-append "P-99, " problem) ,@statement)
        (p (b "Mapping. ") ,@mapping)
        ,@(map (λ (name) `(code/scheme ,(hash-table-ref p99-sources name))) relations)))

; symbols of one character each, for the problems on strings and atoms: (chars "a(b,c)") is (a |(| b |,| c |)|).
(define (chars str) (map (λ (c) (string->symbol (string c))) (string->list str)))
(define (unchars l) (apply string-append (map symbol->string l)))

; Prolog's list library ----------------------------------------------------------------------------------------

(define-relation/p99 (append° l s ls)
  (cond°
    ((null° l) (=° s ls))
    ((fresh° (a d r) (cons° a d l) (cons° a r ls) (append° d s r)))))

(define-relation/p99 (member° x l)
  (fresh° (a d) (cons° a d l) (or° (=° x a) (member° x d))))

; \+ memberchk(X, L), for a list whose elements stay as they are: X differs from each of them.
(define-relation/p99 (not-member° x l)
  (cond°
    ((null° l))
    ((fresh° (a d) (cons° a d l) (≠° x a) (not-member° x d)))))

(define-relation/p99 (select° x l r)
  (fresh° (a d)
    (cons° a d l)
    (or° (and° (=° x a) (=° r d))
         (fresh° (r*) (cons° a r* r) (select° x d r*)))))

(define-relation/p99 (length° l n)
  (cond°
    ((null° l) (=° n 0))
    ((fresh° (a d m) (cons° a d l) (length° d m) (is° n (m) (+ m 1))))))

(define-relation/p99 (between° lo hi x)
  (test° (lo hi) (<= lo hi))
  (or° (=° x lo)
       (fresh° (lo1) (is° lo1 (lo) (+ lo 1)) (between° lo1 hi x))))

(define-relation/p99 (maplist° r l m)
  (cond°
    ((null° l) (null° m))
    ((fresh° (a d b e) (cons° a d l) (cons° b e m) (r a b) (maplist° r d e)))))

; 1. Working with Prolog lists ---------------------------------------------------------------------------------

(define-relation/p99 (my-last° x l)
  (or° (=° l (list x))
       (fresh° (a d) (cons° a d l) (my-last° x d))))

(define-relation/p99 (last-but-one° x l)
  (or° (fresh° (y) (=° l (list x y)))
       (fresh° (a d) (cons° a d l) (last-but-one° x d))))

(define-relation/p99 (element-at° x l k)
  (fresh° (a d)
    (cons° a d l)
    (or° (and° (=° x a) (=° k 1))
         (fresh° (k1) (element-at° x d k1) (is° k (k1) (+ k1 1))))))

; the length as a binary numeral of `(aux kanren arith)`, so that it runs in both directions.
(define-relation/p99 (length/numeral° l n)
  (cond°
    ((null° l) (null° n))
    ((fresh° (a d m) (cons° a d l) (plus° m '(1) n) (length/numeral° d m)))))

(define-relation/p99 (my-reverse° l r) (reverse/acc° l '() r))

(define-relation/p99 (reverse/acc° l acc r)
  (cond°
    ((null° l) (=° acc r))
    ((fresh° (a d) (cons° a d l) (reverse/acc° d (cons a acc) r)))))

(define-relation/p99 (palindrome° l) (my-reverse° l l))

(define-relation/p99 (my-flatten° x f)
  (cond°
    ((null° x) (null° f))
    ((fresh° (a d fa fd) (cons° a d x) (my-flatten° a fa) (my-flatten° d fd) (append° fa fd f)))
    ((test° (x) (not (or (pair? x) (null? x)))) (=° f (list x)))))

(define-relation/p99 (compress° l c)
  (cond°
    ((null° l) (null° c))
    ((fresh° (x) (=° l (list x)) (=° c (list x))))
    ((fresh° (x d) (=° l `(,x ,x . ,d)) (compress° `(,x . ,d) c)))
    ((fresh° (x y d c*) (=° l `(,x ,y . ,d)) (≠° x y) (=° c `(,x . ,c*)) (compress° `(,y . ,d) c*)))))

(define-relation/p99 (pack° l p)
  (cond°
    ((null° l) (null° p))
    ((fresh° (x d run rest p*)
       (cons° x d l)
       (=° p `((,x . ,run) . ,p*))
       (transfer° x d run rest)
       (pack° rest p*)))))

; `run` is the prefix of `l` made of copies of `x`, `rest` what follows it.
(define-relation/p99 (transfer° x l run rest)
  (cond°
    ((null° l) (null° run) (null° rest))
    ((fresh° (y d) (cons° y d l) (≠° x y) (null° run) (=° rest l)))
    ((fresh° (d run*) (cons° x d l) (=° run (cons x run*)) (transfer° x d run* rest)))))

(define-relation/p99 (encode° l e)
  (fresh° (p) (pack° l p) (maplist° run->pair° p e)))

(define-relation/p99 (run->pair° run pair)
  (fresh° (x d n) (cons° x d run) (length° run n) (=° pair (list n x))))

(define-relation/p99 (encode-modified° l e)
  (fresh° (e*) (encode° l e*) (maplist° simplify° e* e)))

(define-relation/p99 (simplify° pair item)
  (fresh° (n x)
    (=° pair (list n x))
    (cond°
      ((=° n 1) (=° item x))
      ((test° (n) (> n 1)) (=° item pair)))))

(define-relation/p99 (decode° e l)
  (cond°
    ((null° e) (null° l))
    ((fresh° (item d run rest) (cons° item d e) (expand° item run) (decode° d rest) (append° run rest l)))))

(define-relation/p99 (expand° item run)
  (cond°
    ((fresh° (n x) (=° item (list n x)) (number° n) (repeat° x n run)))
    ((test° (item) (not (pair? item))) (=° run (list item)))))

(define-relation/p99 (repeat° x n r)
  (cond°
    ((=° n 0) (null° r))
    ((test° (n) (> n 0)) (fresh° (n1 r*) (is° n1 (n) (- n 1)) (cons° x r* r) (repeat° x n1 r*)))))

(define-relation/p99 (encode-direct° l e)
  (cond°
    ((null° l) (null° e))
    ((fresh° (x d n rest item e*)
       (cons° x d l)
       (count° x d 1 n rest)
       (simplify° (list n x) item)
       (cons° item e* e)
       (encode-direct° rest e*)))))

; `n` is `k` plus the number of copies of `x` that `l` begins with, `rest` what follows them.
(define-relation/p99 (count° x l k n rest)
  (cond°
    ((null° l) (=° n k) (null° rest))
    ((fresh° (y d) (cons° y d l) (≠° x y) (=° n k) (=° rest l)))
    ((fresh° (d k1) (cons° x d l) (is° k1 (k) (+ k 1)) (count° x d k1 n rest)))))

(define-relation/p99 (dupli° l d)
  (cond°
    ((null° l) (null° d))
    ((fresh° (a r d*) (cons° a r l) (=° d `(,a ,a . ,d*)) (dupli° r d*)))))

(define-relation/p99 (dupli/n° l n d)
  (cond°
    ((null° l) (null° d))
    ((fresh° (a r xs d*) (cons° a r l) (repeat° a n xs) (append° xs d* d) (dupli/n° r n d*)))))

(define-relation/p99 (drop° l n r) (drop/k° l n 1 r))

(define-relation/p99 (drop/k° l n k r)
  (cond°
    ((null° l) (null° r))
    ((fresh° (a d) (cons° a d l) (=° k n) (drop/k° d n 1 r)))
    ((fresh° (a d r* k1) (cons° a d l) (test° (k n) (< k n)) (is° k1 (k) (+ k 1)) (cons° a r* r) (drop/k° d n k1 r*)))))

(define-relation/p99 (split° l n l1 l2)
  (cond°
    ((=° n 0) (null° l1) (=° l2 l))
    ((fresh° (a d l1* n1)
       (test° (n) (> n 0))
       (cons° a d l)
       (cons° a l1* l1)
       (is° n1 (n) (- n 1))
       (split° d n1 l1* l2)))))

(define-relation/p99 (slice° l i k s)
  (fresh° (i1 n before rest after)
    (is° i1 (i) (- i 1))
    (is° n (i k) (+ (- k i) 1))
    (split° l i1 before rest)
    (split° rest n s after)))

(define-relation/p99 (rotate° l n r)
  (fresh° (len m l1 l2)
    (length° l len)
    (is° m (n len) (modulo n len))
    (split° l m l1 l2)
    (append° l2 l1 r)))

(define-relation/p99 (remove-at° x l k r)
  (cond°
    ((=° k 1) (cons° x r l))
    ((fresh° (a d d* k1)
       (test° (k) (> k 1))
       (cons° a d l)
       (cons° a d* r)
       (is° k1 (k) (- k 1))
       (remove-at° x d k1 d*)))))

(define-relation/p99 (insert-at° x l k r) (remove-at° x r k l))

(define-relation/p99 (range° i k l)
  (cond°
    ((=° i k) (=° l (list i)))
    ((fresh° (i1 l*) (test° (i k) (< i k)) (is° i1 (i) (+ i 1)) (cons° i l* l) (range° i1 k l*)))))

(define-relation/p99 (rnd-select° l n r)
  (cond°
    ((=° n 0) (null° r))
    ((fresh° (len k x rest r* n1)
       (test° (n) (> n 0))
       (length° l len)
       (is° k (len) (+ 1 (pseudo-random-integer len)))
       (remove-at° x l k rest)
       (cons° x r* r)
       (is° n1 (n) (- n 1))
       (rnd-select° rest n1 r*)))))

(define-relation/p99 (lotto° n m l)
  (fresh° (all) (range° 1 m all) (rnd-select° all n l)))

(define-relation/p99 (rnd-permu° l p)
  (fresh° (n) (length° l n) (rnd-select° l n p)))

(define-relation/p99 (combination° k l c)
  (cond°
    ((=° k 0) (null° c))
    ((fresh° (x xs c* k1) (test° (k) (> k 0)) (cons° x xs l) (is° k1 (k) (- k 1)) (cons° x c* c) (combination° k1 xs c*)))
    ((fresh° (x xs) (test° (k) (> k 0)) (cons° x xs l) (test° (k xs) (<= k (length xs))) (combination° k xs c)))))

; as combination°, and `rest` keeps the elements left out, in their order.
(define-relation/p99 (combination/rest° k l c rest)
  (cond°
    ((=° k 0) (null° c) (=° rest l))
    ((fresh° (x xs c* k1)
       (test° (k) (> k 0)) (cons° x xs l) (is° k1 (k) (- k 1)) (cons° x c* c) (combination/rest° k1 xs c* rest)))
    ((fresh° (x xs rest*)
       (test° (k) (> k 0)) (cons° x xs l) (test° (k xs) (<= k (length xs))) (cons° x rest* rest) (combination/rest° k xs c rest*)))))

(define-relation/p99 (group° l ns gs)
  (cond°
    ((null° ns) (null° l) (null° gs))
    ((fresh° (n ns* g gs* rest) (cons° n ns* ns) (cons° g gs* gs) (combination/rest° n l g rest) (group° rest ns* gs*)))))

(define-relation/p99 (group3° l g1 g2 g3) (group° l '(2 3 4) (list g1 g2 g3)))

; keysort/2 is stable, as CHICKEN's merge sort is.
(define (keysort pairs) (sort pairs (λ (a b) (< (car a) (car b)))))

(define-relation/p99 (keyed-by-length° x p)
  (fresh° (n) (=° p (cons n x)) (length° x n)))

(define-relation/p99 (lsort° l s)
  (fresh° (keyed sorted)
    (maplist° keyed-by-length° l keyed)
    (is° sorted (keyed) (keysort keyed))
    (maplist° keyed-by-length° s sorted)))

(define-relation/p99 (keyed-by-frequency° l x p)
  (fresh° (n f same)
    (=° p (cons f x))
    (length° x n)
    (fresh° (y) (findall° y (and° (member° y l) (length° y n)) same))
    (length° same f)))

(define-relation/p99 (lfsort° l s)
  (fresh° (keyed sorted)
    (maplist° (λ (x p) (keyed-by-frequency° l x p)) l keyed)
    (is° sorted (keyed) (keysort keyed))
    (maplist° (λ (x p) (fresh° (f) (=° p (cons f x)))) s sorted)))

; 2. Arithmetic -------------------------------------------------------------------------------------------------

(define (isqrt n) (call-with-values (λ () (exact-integer-sqrt n)) (λ (r _) r)))

; P is prime when it is greater than 1 and has no factor between 2 and its square root.
(define-relation/p99 (is-prime° p)
  (test° (p) (> p 1))
  (not° (has-factor° p 2)))

(define-relation/p99 (has-factor° n f)
  (test° (n f) (<= (* f f) n))
  (or° (test° (n f) (zero? (modulo n f)))
       (fresh° (f1) (is° f1 (f) (if (= f 2) 3 (+ f 2))) (has-factor° n f1))))

(define-relation/p99 (gcd° a b g)
  (cond°
    ((=° b 0) (=° g a))
    ((fresh° (r) (test° (b) (> b 0)) (is° r (a b) (modulo a b)) (gcd° b r g)))))

; `G is gcd(36,63)`: running the relation makes it an arithmetic function, usable inside `is°`.
(define (p99-gcd a b) (car (run* (g) (gcd° a b g))))

(define-relation/p99 (coprime° a b) (gcd° a b 1))

(define-relation/p99 (totient-phi° m phi)
  (cond°
    ((=° m 1) (=° phi 1))
    ((test° (m) (> m 1)) (t-phi° m 1 0 phi))))

; `phi` is `c` plus the number of the r between `r` and m-1 coprime to `m`.
(define-relation/p99 (t-phi° m r c phi)
  (cond°
    ((=° r m) (=° phi c))
    ((fresh° (r1 c1)
       (test° (r m) (< r m))
       (if° (coprime° r m) (is° c1 (c) (+ c 1)) (=° c1 c))
       (is° r1 (r) (+ r 1))
       (t-phi° m r1 c1 phi)))))

(define-relation/p99 (prime-factors° n l) (factors° n 2 l))

; `l` are the prime factors of `n`, none smaller than `f`.
(define-relation/p99 (factors° n f l)
  (cond°
    ((=° n 1) (null° l))
    ((test° (n f) (and (> n 1) (> (* f f) n))) (=° l (list n)))
    ((fresh° (n1 l*)
       (test° (n f) (and (> n 1) (<= (* f f) n) (zero? (modulo n f))))
       (is° n1 (n f) (quotient n f))
       (cons° f l* l)
       (factors° n1 f l*)))
    ((fresh° (f1)
       (test° (n f) (and (> n 1) (<= (* f f) n) (not (zero? (modulo n f)))))
       (is° f1 (f) (if (= f 2) 3 (+ f 2)))
       (factors° n f1 l)))))

(define-relation/p99 (prime-factors-mult° n l)
  (fresh° (fs e)
    (prime-factors° n fs)
    (encode° fs e)
    (maplist° (λ (nx xn) (fresh° (k x) (=° nx (list k x)) (=° xn (list x k)))) e l)))

(define-relation/p99 (totient-improved° m phi)
  (fresh° (fs) (prime-factors-mult° m fs) (phi-product° fs 1 phi)))

(define-relation/p99 (phi-product° fs acc phi)
  (cond°
    ((null° fs) (=° phi acc))
    ((fresh° (p k d acc1)
       (cons° (list p k) d fs)
       (is° acc1 (acc p k) (* acc (- p 1) (expt p (- k 1))))
       (phi-product° d acc1 phi)))))

(define-relation/p99 (prime-list° lo hi ps)
  (fresh° (p) (findall° p (and° (between° lo hi p) (is-prime° p)) ps)))

; the first decomposition in the order of P: `if°` tries P before trying P+1, as Prolog's depth-first search
; and cut do, while a disjunction would interleave the candidates and answer whichever succeeds first.
(define-relation/p99 (goldbach° n l)
  (test° (n) (and (even? n) (> n 2)))
  (goldbach/from° n 2 l))

(define-relation/p99 (goldbach/from° n p l)
  (fresh° (q)
    (test° (n p) (<= p (quotient n 2)))
    (is° q (n p) (- n p))
    (if° (and° (is-prime° p) (is-prime° q))
         (=° l (list p q))
         (fresh° (p1) (is° p1 (p) (+ p 1)) (goldbach/from° n p1 l)))))

; the compositions of the even numbers between `lo` and `hi` whose smaller prime is greater than `limit`, one
; number after the other, so that the rows come in order.
(define-relation/p99 (goldbach-list° lo hi limit rows)
  (cond°
    ((test° (lo hi) (> lo hi)) (null° rows))
    ((fresh° (lo1 row rows*)
       (test° (lo hi) (<= lo hi))
       (if° (goldbach-row° lo limit row) (cons° row rows* rows) (=° rows* rows))
       (is° lo1 (lo) (+ lo 1))
       (goldbach-list° lo1 hi limit rows*)))))

(define-relation/p99 (goldbach-row° n limit row)
  (fresh° (p q)
    (test° (n) (and (even? n) (> n 2)))
    (goldbach° n (list p q))
    (test° (p limit) (> p limit))
    (=° row (list n p q))))

(define (goldbach-lines rows) (map (λ (r) (conc (car r) " = " (cadr r) " + " (caddr r))) rows))

; 3. Logic and codes --------------------------------------------------------------------------------------------

; the truth values are the atoms `true` and `fail`, as the tables of the page print them.
(define-relation/p99 (truth° v) (or° (=° v 'true) (=° v 'fail)))

(define (truth b) (if b 'true 'fail))
(define (true? v) (eq? v 'true))

(define-relation/p99 (connective° op a b v)
  (truth° a)
  (truth° b)
  (is° v (op a b)
       (let ((a (true? a)) (b (true? b)))
         (truth (case op
                  ((and) (and a b))
                  ((or) (or a b))
                  ((nand) (not (and a b)))
                  ((nor) (not (or a b)))
                  ((xor) (not (eq? a b)))
                  ((impl) (or (not a) b))
                  ((equ) (eq? a b)))))))

(define-relation/p99 (negation° a v)
  (cond° ((=° a 'true) (=° v 'fail)) ((=° a 'fail) (=° v 'true))))

(define p99-connectives '(and or nand nor xor impl equ))

; a logical variable is a symbol, bound in the environment `env` to a truth value.
(define-relation/p99 (lookup° env x v)
  (fresh° (y w d)
    (cons° (cons y w) d env)
    (cond° ((=° x y) (=° v w))
           ((≠° x y) (lookup° d x v)))))

(define-relation/p99 (eval° env e v)
  (cond°
    ((=° e 'true) (=° v 'true))
    ((=° e 'fail) (=° v 'fail))
    ((symbol° e) (not-member° e '(true fail)) (lookup° env e v))
    ((fresh° (a va) (=° e `(not ,a)) (eval° env a va) (negation° va v)))
    ((fresh° (op a b va vb)
       (=° e `(,op ,a ,b))
       (member° op p99-connectives)
       (eval° env a va)
       (eval° env b vb)
       (connective° op va vb v)))))

(define-relation/p99 (assignment° vars env)
  (cond°
    ((null° vars) (null° env))
    ((fresh° (x d v env*) (cons° x d vars) (truth° v) (cons° (cons x v) env* env) (assignment° d env*)))))

; the rows in the order in which Prolog's backtracking prints them, `true` before `fail`.
(define (row<? r s) (and (pair? r) (or (and (true? (car r)) (not (true? (car s)))) (and (eq? (car r) (car s)) (row<? (cdr r) (cdr s))))))

(define-relation/p99 (table° vars e rows)
  (fresh° (row rows*)
    (findall° row
              (fresh° (env v vals)
                (assignment° vars env)
                (eval° env e v)
                (maplist° (λ (binding w) (fresh° (x) (=° binding (cons x w)))) env vals)
                (append° vals (list v) row))
              rows*)
    (is° rows (rows*) (sort rows* row<?))))

(define (table-lines rows) (map (λ (row) (string-intersperse (map symbol->string row) "  ")) rows))

; the operators by increasing precedence, as in Java: `not` binds tighter than all of them.
(define p99-levels '((equ) (impl) (or nor) (xor) (and nand)))

; a token list `ts` is the infix form of the prefix expression `e`; operators of the same level associate to
; the left, so the operator of a level splits the list at its last occurrence outside parentheses.
(define-relation/p99 (infix° levels ts e)
  (cond°
    ((null° levels) (unary° ts e))
    ((fresh° (ops higher left op right el er)
       (cons° ops higher levels)
       (append° left (cons op right) ts)
       (member° op ops)
       (infix° levels left el)
       (infix° higher right er)
       (=° e (list op el er))))
    ((fresh° (ops higher) (cons° ops higher levels) (infix° higher ts e)))))

(define-relation/p99 (unary° ts e)
  (cond°
    ((fresh° (rest e*) (cons° 'not rest ts) (unary° rest e*) (=° e (list 'not e*))))
    ((fresh° (t) (=° ts (list t)) (primary° t e)))))

(define-relation/p99 (primary° t e)
  (cond°
    ((symbol° t) (not-member° t (cons 'not p99-connectives)) (=° e t))
    ((fresh° (a d) (cons° a d t) (infix° p99-levels t e)))))

(define-relation/p99 (table/infix° vars ts rows)
  (fresh° (e) (infix° p99-levels ts e) (table° vars e rows)))

(define ((prefix° p) s ps) (is° ps (s) (string-append p s)))

(define-relation/p99 (gray° n c)
  (cond°
    ((=° n 1) (=° c '("0" "1")))
    ((fresh° (n1 c1 r1 zeros ones)
       (test° (n) (> n 1))
       (is° n1 (n) (- n 1))
       (gray° n1 c1)
       (my-reverse° c1 r1)
       (maplist° (prefix° "0") c1 zeros)
       (maplist° (prefix° "1") r1 ones)
       (append° zeros ones c)))))

; result caching: as `asserta/1` would, the first computation of a code is stored, and read back afterwards.
(define gray-cache (make-hash-table))

(define-relation/p99 (gray/cached° n c)
  (project° ((n n))
    (if (hash-table-exists? gray-cache n)
        (=° c (hash-table-ref gray-cache n))
        (fresh° (c*) (gray° n c*) (project° ((c* c*)) (begin (hash-table-set! gray-cache n c*) (=° c c*)))))))

; the frequency table holds `(fr s f)` terms, the code table `(hc s c)` terms; a Huffman tree is a symbol or the
; list of its two subtrees, the queue a list of `(f . tree)` pairs.
(define-relation/p99 (huffman° fs hs)
  (fresh° (q tree hs*)
    (maplist° (λ (fr p) (fresh° (s f) (=° fr `(fr ,s ,f)) (=° p (cons f s)))) fs q)
    (huffman-tree° q tree)
    (codes° tree '() hs*)
    (is° hs (hs*) (sort/terms hs*))))

(define-relation/p99 (huffman-tree° q tree)
  (fresh° (sorted)
    (is° sorted (q) (keysort q))
    (cond°
      ((fresh° (f) (=° sorted (list (cons f tree)))))
      ((fresh° (f1 t1 f2 t2 rest f)
         (=° sorted `((,f1 . ,t1) (,f2 . ,t2) . ,rest))
         (is° f (f1 f2) (+ f1 f2))
         (huffman-tree° `((,f ,t1 ,t2) . ,rest) tree))))))

; `path` is the reversed code of `tree`, whose leaves get the codes `hs`.
(define-relation/p99 (codes° tree path hs)
  (cond°
    ((symbol° tree) (is° hs (tree path) `((hc ,tree ,(list->string (reverse path))))))
    ((fresh° (l r hl hr) (=° tree (list l r)) (codes° l (cons #\0 path) hl) (codes° r (cons #\1 path) hr) (append° hl hr hs)))))

; 4. Binary trees -----------------------------------------------------------------------------------------------
;
; `nil` is the empty tree and `(t X L R)` the tree t(X,L,R).

(define p99-T1 '(t a (t b (t d nil nil) (t e nil nil)) (t c nil (t f (t g nil nil) nil))))

(define-relation/p99 (istree° t)
  (cond°
    ((=° t 'nil))
    ((fresh° (x l r) (=° t `(t ,x ,l ,r)) (istree° l) (istree° r)))))

(define-relation/p99 (cbal-tree° n t)
  (cond°
    ((=° n 0) (=° t 'nil))
    ((fresh° (h1 h2 nl nr l r)
       (test° (n) (> n 0))
       (is° h1 (n) (quotient (- n 1) 2))
       (is° h2 (n h1) (- n 1 h1))
       (distrib° h1 h2 nl nr)
       (=° t `(t x ,l ,r))
       (cbal-tree° nl l)
       (cbal-tree° nr r)))))

; the sizes `a` and `b` go to the two subtrees in either order, once when they are equal.
(define-relation/p99 (distrib° a b x y)
  (or° (and° (=° x a) (=° y b))
       (and° (test° (a b) (not (= a b))) (=° x b) (=° y a))))

(define-relation/p99 (mirror° a b)
  (cond°
    ((=° a 'nil) (=° b 'nil))
    ((fresh° (x l1 r1 y l2 r2) (=° a `(t ,x ,l1 ,r1)) (=° b `(t ,y ,l2 ,r2)) (mirror° l1 r2) (mirror° r1 l2)))))

(define-relation/p99 (symmetric° t)
  (cond°
    ((=° t 'nil))
    ((fresh° (x l r) (=° t `(t ,x ,l ,r)) (mirror° l r)))))

(define-relation/p99 (add° x t t2)
  (cond°
    ((=° t 'nil) (=° t2 `(t ,x nil nil)))
    ((fresh° (l r) (=° t `(t ,x ,l ,r)) (=° t2 t)))
    ((fresh° (y l r l2) (=° t `(t ,y ,l ,r)) (test° (x y) (< x y)) (=° t2 `(t ,y ,l2 ,r)) (add° x l l2)))
    ((fresh° (y l r r2) (=° t `(t ,y ,l ,r)) (test° (x y) (> x y)) (=° t2 `(t ,y ,l ,r2)) (add° x r r2)))))

(define-relation/p99 (construct° l t) (construct/acc° l 'nil t))

(define-relation/p99 (construct/acc° l t0 t)
  (cond°
    ((null° l) (=° t t0))
    ((fresh° (x d t1) (cons° x d l) (add° x t0 t1) (construct/acc° d t1 t)))))

(define-relation/p99 (test-symmetric° l) (fresh° (t) (construct° l t) (symmetric° t)))

(define-relation/p99 (sym-cbal-trees° n ts)
  (fresh° (t) (findall° t (and° (cbal-tree° n t) (symmetric° t)) ts)))

; the smarter generator: a symmetric tree is a left subtree and its mirror image, so only the left one is chosen.
(define-relation/p99 (sym-cbal-tree° n t)
  (cond°
    ((=° n 0) (=° t 'nil))
    ((fresh° (h l r) (test° (n) (odd? n)) (is° h (n) (quotient (- n 1) 2)) (cbal-tree° h l) (mirror° l r) (=° t `(t x ,l ,r))))))

(define-relation/p99 (hbal-tree° h t)
  (cond°
    ((=° h 0) (=° t 'nil))
    ((=° h 1) (=° t '(t x nil nil)))
    ((fresh° (h1 h2 hl hr l r)
       (test° (h) (> h 1))
       (is° h1 (h) (- h 1))
       (is° h2 (h) (- h 2))
       (heights° h1 h2 hl hr)
       (=° t `(t x ,l ,r))
       (hbal-tree° hl l)
       (hbal-tree° hr r)))))

; the heights of the subtrees of a height-balanced tree whose higher subtree has height `h1` = `h2` + 1.
(define-relation/p99 (heights° h1 h2 hl hr)
  (or° (and° (=° hl h1) (=° hr h1))
       (and° (=° hl h1) (=° hr h2))
       (and° (=° hl h2) (=° hr h1))))

; MinN(H) = 1 + MinN(H-1) + MinN(H-2), computed upwards from MinN(0) = 0 and MinN(1) = 1 with two accumulators:
; the doubly recursive statement takes exponential time, and `nodes-split°` asks for it at every node.
(define-relation/p99 (min-nodes° h n) (min-nodes/acc° h 0 1 n))

(define-relation/p99 (min-nodes/acc° h a b n)
  (cond°
    ((=° h 0) (=° n a))
    ((fresh° (h1 c) (test° (h) (> h 0)) (is° h1 (h) (- h 1)) (is° c (a b) (+ a b 1)) (min-nodes/acc° h1 b c n)))))

(define-relation/p99 (max-height° n h) (max-height/from° n 0 h))

(define-relation/p99 (max-height/from° n h0 h)
  (fresh° (h1 m)
    (is° h1 (h0) (+ h0 1))
    (min-nodes° h1 m)
    (if° (test° (m n) (> m n)) (=° h h0) (max-height/from° n h1 h))))

; a tree of height H has at most 2**H - 1 nodes.
(define-relation/p99 (min-height° n h) (is° h (n) (integer-length n)))

(define-relation/p99 (hbal-tree-nodes° n t)
  (fresh° (lo hi h) (min-height° n lo) (max-height° n hi) (between° lo hi h) (hbal/nodes° h n t)))

; a height-balanced tree of height `h` with `n` nodes: the nodes are split between the subtrees before
; recursing, within the bounds of their heights, so that no tree of another size is ever built.
(define-relation/p99 (hbal/nodes° h n t)
  (cond°
    ((=° h 0) (=° n 0) (=° t 'nil))
    ((fresh° (h1 h2 hl hr nl nr l r)
       (test° (h) (> h 0))
       (is° h1 (h) (- h 1))
       (is° h2 (h) (- h 2))
       (heights° h1 h2 hl hr)
       (nodes-split° hl hr n nl nr)
       (=° t `(t x ,l ,r))
       (hbal/nodes° hl nl l)
       (hbal/nodes° hr nr r)))))

(define-relation/p99 (nodes-split° hl hr n nl nr)
  (fresh° (lo lo2)
    (min-nodes° hl lo)
    (min-nodes° hr lo2)
    (fresh° (hi) (is° hi (hl) (- (expt 2 hl) 1)) (between° lo hi nl))
    (is° nr (n nl) (- n 1 nl))
    (test° (nr lo2 hr) (<= lo2 nr (- (expt 2 hr) 1)))))

(define-relation/p99 (count-leaves° t n)
  (cond°
    ((=° t 'nil) (=° n 0))
    ((fresh° (x) (=° t `(t ,x nil nil)) (=° n 1)))
    ((fresh° (x l r nl nr)
       (=° t `(t ,x ,l ,r)) (≠° (list l r) '(nil nil))
       (count-leaves° l nl) (count-leaves° r nr) (is° n (nl nr) (+ nl nr))))))

(define-relation/p99 (leaves° t s)
  (cond°
    ((=° t 'nil) (null° s))
    ((fresh° (x) (=° t `(t ,x nil nil)) (=° s (list x))))
    ((fresh° (x l r sl sr)
       (=° t `(t ,x ,l ,r)) (≠° (list l r) '(nil nil))
       (leaves° l sl) (leaves° r sr) (append° sl sr s)))))

(define-relation/p99 (internals° t s)
  (cond°
    ((=° t 'nil) (null° s))
    ((fresh° (x) (=° t `(t ,x nil nil)) (null° s)))
    ((fresh° (x l r sl sr s*)
       (=° t `(t ,x ,l ,r)) (≠° (list l r) '(nil nil))
       (internals° l sl) (internals° r sr) (append° sl sr s*) (cons° x s* s)))))

(define-relation/p99 (atlevel° t lv s)
  (cond°
    ((=° t 'nil) (null° s))
    ((fresh° (x l r) (=° t `(t ,x ,l ,r)) (=° lv 1) (=° s (list x))))
    ((fresh° (x l r lv1 sl sr)
       (=° t `(t ,x ,l ,r))
       (test° (lv) (> lv 1))
       (is° lv1 (lv) (- lv 1))
       (atlevel° l lv1 sl) (atlevel° r lv1 sr) (append° sl sr s)))))

(define-relation/p99 (levelorder° t s) (levelorder/from° t 1 s))

(define-relation/p99 (levelorder/from° t lv s)
  (fresh° (here)
    (atlevel° t lv here)
    (cond°
      ((null° here) (null° s))
      ((fresh° (a d lv1 rest) (cons° a d here) (is° lv1 (lv) (+ lv 1)) (levelorder/from° t lv1 rest) (append° here rest s))))))

(define-relation/p99 (complete-binary-tree° n t) (cbt/address° 1 n t))

; the node at address `a` exists when a <= n, and its successors are at the addresses 2a and 2a+1.
(define-relation/p99 (cbt/address° a n t)
  (cond°
    ((test° (a n) (> a n)) (=° t 'nil))
    ((fresh° (al ar l r)
       (test° (a n) (<= a n))
       (is° al (a) (* 2 a))
       (is° ar (a) (+ (* 2 a) 1))
       (=° t `(t x ,l ,r))
       (cbt/address° al n l)
       (cbt/address° ar n r)))))

(define-relation/p99 (bt-nodes° t n)
  (cond°
    ((=° t 'nil) (=° n 0))
    ((fresh° (x l r nl nr) (=° t `(t ,x ,l ,r)) (bt-nodes° l nl) (bt-nodes° r nr) (is° n (nl nr) (+ 1 nl nr))))))

; in level order, with `nil` for the empty successors, a complete tree has all its nodes before the first `nil`.
(define (left-adjusted? t)
  (let loop ((queue (list t)) (seen-nil #f))
    (cond
      ((null? queue) #t)
      ((eq? (car queue) 'nil) (loop (cdr queue) #t))
      (seen-nil #f)
      (else (loop (append (cdr queue) (list (caddr (car queue)) (cadddr (car queue)))) #f)))))

(define p99-tree64 '(t n (t k (t c (t a nil nil) (t h (t g (t e nil nil) nil) nil)) (t m nil nil)) (t u (t p nil (t s (t q nil nil) nil)) nil)))
(define p99-tree65 '(t n (t k (t c (t a nil nil) (t e (t d nil nil) (t g nil nil))) (t m nil nil)) (t u (t p nil (t q nil nil)) nil)))

(define-relation/p99 (layout-binary-tree° t pt) (fresh° (x) (layout1° t pt 1 x 1)))

; the nodes of `t` take the inorder positions from `xin` on, and `xout` is the first one left.
(define-relation/p99 (layout1° t pt xin xout y)
  (cond°
    ((=° t 'nil) (=° pt 'nil) (=° xout xin))
    ((fresh° (w l r pl pr x x1 y1)
       (=° t `(t ,w ,l ,r))
       (is° y1 (y) (+ y 1))
       (layout1° l pl xin x y1)
       (is° x1 (x) (+ x 1))
       (layout1° r pr x1 xout y1)
       (=° pt `(t ,w ,x ,y ,pl ,pr))))))

(define-relation/p99 (height° t h)
  (cond°
    ((=° t 'nil) (=° h 0))
    ((fresh° (x l r hl hr) (=° t `(t ,x ,l ,r)) (height° l hl) (height° r hr) (is° h (hl hr) (+ 1 (max hl hr)))))))

(define-relation/p99 (left-depth° t k)
  (cond°
    ((=° t 'nil) (=° k 0))
    ((fresh° (x l r k1) (=° t `(t ,x ,l ,r)) (left-depth° l k1) (is° k (k1) (+ k1 1))))))

; on a tree of height H the successors of a node at level Y are 2**(H-Y-1) columns away, and the root is placed
; so that the leftmost node lands on column 1.
(define-relation/p99 (layout-binary-tree2° t pt)
  (fresh° (h k x0 d0)
    (height° t h)
    (left-depth° t k)
    (is° x0 (h k) (+ 1 (apply + (map (λ (y) (expt 2 (- h y 1))) (iota (max 0 (- k 1)) 1)))))
    (is° d0 (h) (expt 2 (- h 2)))
    (layout2° t pt x0 1 d0)))

(define-relation/p99 (layout2° t pt x y d)
  (cond°
    ((=° t 'nil) (=° pt 'nil))
    ((fresh° (w l r pl pr xl xr y1 d1)
       (=° t `(t ,w ,l ,r))
       (is° xl (x d) (- x d))
       (is° xr (x d) (+ x d))
       (is° y1 (y) (+ y 1))
       (is° d1 (d) (/ d 2))
       (layout2° l pl xl y1 d1)
       (layout2° r pr xr y1 d1)
       (=° pt `(t ,w ,x ,y ,pl ,pr))))))

; a contour lists, level by level from the node down, the column of the leftmost (rightmost) node relative to it.
(define (contour-shift c k) (map (λ (x) (+ x k)) c))
(define (contour-merge f a b)
  (cond ((null? a) b) ((null? b) a) (else (cons (f (car a) (car b)) (contour-merge f (cdr a) (cdr b))))))
; the smallest distance d >= 1 to the successors that keeps the right contour `rcl` of the left subtree and the
; left contour `lcr` of the right one at least a column apart on every level they share.
(define (separation rcl lcr)
  (apply max 1 (map (λ (r l) (quotient (+ 2 (- r l)) 2)) (take rcl (min (length rcl) (length lcr))) (take lcr (min (length rcl) (length lcr))))))

; `st` is `t` with the distance `d` to the successors in each node, `lc` and `rc` its contours.
(define-relation/p99 (spread° t st lc rc)
  (cond°
    ((=° t 'nil) (=° st 'nil) (null° lc) (null° rc))
    ((fresh° (w l r sl sr lcl rcl lcr rcr d)
       (=° t `(t ,w ,l ,r))
       (spread° l sl lcl rcl)
       (spread° r sr lcr rcr)
       (is° d (rcl lcr) (separation rcl lcr))
       (is° lc (lcl lcr d) (cons 0 (contour-merge min (contour-shift lcl (- d)) (contour-shift lcr d))))
       (is° rc (rcl rcr d) (cons 0 (contour-merge max (contour-shift rcl (- d)) (contour-shift rcr d))))
       (=° st `(t ,w ,d ,sl ,sr))))))

(define-relation/p99 (place° st x y pt)
  (cond°
    ((=° st 'nil) (=° pt 'nil))
    ((fresh° (w d sl sr pl pr xl xr y1)
       (=° st `(t ,w ,d ,sl ,sr))
       (is° xl (x d) (- x d))
       (is° xr (x d) (+ x d))
       (is° y1 (y) (+ y 1))
       (place° sl xl y1 pl)
       (place° sr xr y1 pr)
       (=° pt `(t ,w ,x ,y ,pl ,pr))))))

(define-relation/p99 (layout-binary-tree3° t pt)
  (fresh° (st lc rc x0) (spread° t st lc rc) (is° x0 (lc) (- 1 (apply min 0 lc))) (place° st x0 1 pt)))

; the strings are lists of one-character symbols, see `chars`.
(define-relation/p99 (node-letter° x)
  (symbol° x)
  (not-member° x '(|(| |)| |,| |.| ^)))

(define-relation/p99 (tree-dl° t s0 s)
  (cond°
    ((=° t 'nil) (=° s0 s))
    ((fresh° (x) (=° t `(t ,x nil nil)) (cons° x s s0) (node-letter° x)))
    ((fresh° (x l r s1 s2)
       (=° t `(t ,x ,l ,r))
       (≠° (list l r) '(nil nil))
       (=° s0 `(,x |(| . ,s1))
       (node-letter° x)
       (tree-dl° l s1 (cons '|,| s2))
       (tree-dl° r s2 (cons '|)| s))))))

(define-relation/p99 (tree-string° t s) (tree-dl° t s '()))

(define-relation/p99 (preorder-dl° t s0 s)
  (cond°
    ((=° t 'nil) (=° s0 s))
    ((fresh° (x l r s1 s2) (=° t `(t ,x ,l ,r)) (cons° x s1 s0) (preorder-dl° l s1 s2) (preorder-dl° r s2 s)))))

(define-relation/p99 (inorder-dl° t s0 s)
  (cond°
    ((=° t 'nil) (=° s0 s))
    ((fresh° (x l r s1 s2) (=° t `(t ,x ,l ,r)) (inorder-dl° l s0 s1) (cons° x s2 s1) (inorder-dl° r s2 s)))))

; the preorder, which consumes a node before its subtrees, generates the candidates; the inorder checks them.
(define-relation/p99 (pre-in-tree° pre in t) (preorder-dl° t pre '()) (inorder-dl° t in '()))

(define-relation/p99 (dotstring-dl° t s0 s)
  (cond°
    ((=° t 'nil) (cons° '|.| s s0))
    ((fresh° (x l r s1 s2)
       (=° t `(t ,x ,l ,r))
       (cons° x s1 s0)
       (node-letter° x)
       (dotstring-dl° l s1 s2)
       (dotstring-dl° r s2 s)))))

(define-relation/p99 (tree-dotstring° t s) (dotstring-dl° t s '()))

; 5. Multiway trees ---------------------------------------------------------------------------------------------
;
; `(t X F)` is the tree t(X,F), F the list of its successors.

(define p99-mtree '(t a ((t f ((t g ()))) (t c ()) (t b ((t d ()) (t e ()))))))

(define-relation/p99 (mtree° t) (fresh° (x f) (=° t `(t ,x ,f)) (forest° f)))

(define-relation/p99 (forest° f)
  (cond°
    ((null° f))
    ((fresh° (a d) (cons° a d f) (mtree° a) (forest° d)))))

(define-relation/p99 (nnodes° t n)
  (fresh° (x f m) (=° t `(t ,x ,f)) (nnodes/forest° f m) (is° n (m) (+ m 1))))

(define-relation/p99 (nnodes/forest° f n)
  (cond°
    ((null° f) (=° n 0))
    ((fresh° (a d na nd) (cons° a d f) (nnodes° a na) (nnodes/forest° d nd) (is° n (na nd) (+ na nd))))))

; the flow (o,i): the nodes but the root are split among the successors before recursing.
(define-relation/p99 (nnodes/gen° t n)
  (fresh° (x f m) (test° (n) (> n 0)) (=° t `(t ,x ,f)) (is° m (n) (- n 1)) (forest/gen° f m)))

(define-relation/p99 (forest/gen° f n)
  (cond°
    ((=° n 0) (null° f))
    ((fresh° (a d k rest)
       (test° (n) (> n 0))
       (between° 1 n k)
       (is° rest (n k) (- n k))
       (cons° a d f)
       (nnodes/gen° a k)
       (forest/gen° d rest)))))

(define-relation/p99 (mtree-dl° t s0 s)
  (fresh° (x f s1 s2)
    (=° t `(t ,x ,f))
    (cons° x s1 s0)
    (node-letter° x)
    (mforest-dl° f s1 s2)
    (cons° '^ s s2)))

(define-relation/p99 (mforest-dl° f s0 s)
  (cond°
    ((null° f) (=° s0 s))
    ((fresh° (a d s1) (cons° a d f) (mtree-dl° a s0 s1) (mforest-dl° d s1 s)))))

(define-relation/p99 (mtree-string° t s) (mtree-dl° t s '()))

(define-relation/p99 (ipl° t n) (ipl/depth° t 0 n))

(define-relation/p99 (ipl/depth° t d n)
  (fresh° (x f d1 m) (=° t `(t ,x ,f)) (is° d1 (d) (+ d 1)) (ipl/forest° f d1 m) (is° n (d m) (+ d m))))

(define-relation/p99 (ipl/forest° f d n)
  (cond°
    ((null° f) (=° n 0))
    ((fresh° (a r na nr) (cons° a r f) (ipl/depth° a d na) (ipl/forest° r d nr) (is° n (na nr) (+ na nr))))))

(define-relation/p99 (bottom-up-dl° t s0 s)
  (fresh° (x f s1) (=° t `(t ,x ,f)) (bu-forest-dl° f s0 s1) (cons° x s s1)))

(define-relation/p99 (bu-forest-dl° f s0 s)
  (cond°
    ((null° f) (=° s0 s))
    ((fresh° (a d s1) (cons° a d f) (bottom-up-dl° a s0 s1) (bu-forest-dl° d s1 s)))))

(define-relation/p99 (bottom-up° t s) (bottom-up-dl° t s '()))

; a leaf is its atom, any other node the list of its atom and its successors.
(define-relation/p99 (ltl-dl° t s0 s)
  (cond°
    ((fresh° (x) (=° t `(t ,x ())) (cons° x s s0) (node-letter° x)))
    ((fresh° (x f a d s1)
       (=° t `(t ,x ,f))
       (cons° a d f)
       (=° s0 `(|(| ,x . ,s1))
       (node-letter° x)
       (ltl-forest-dl° f s1 (cons '|)| s))))))

(define-relation/p99 (ltl-forest-dl° f s0 s)
  (cond°
    ((null° f) (=° s0 s))
    ((fresh° (a d s1) (cons° a d f) (ltl-dl° a s0 s1) (ltl-forest-dl° d s1 s)))))

(define-relation/p99 (tree-ltl° t ltl) (ltl-dl° t ltl '()))

; 6. Graphs -----------------------------------------------------------------------------------------------------
;
; The graph-term form is `(graph Nodes Edges)` with edges `(e X Y)`, X before Y, or `(digraph Nodes Arcs)` with arcs
; `(a X Y)`; a label is one more element, `(e X Y L)` or `(a X Y L)`. The adjacency-list form is a list of
; `(n X Neighbours)`, a labelled neighbour being `(Y / L)`. The human-friendly form is a list of `(X - Y)` edges,
; `(X > Y)` arcs, `(X - Y / L)` and `(X > Y / L)` labelled ones, and isolated nodes.

(define p99-graph '(graph (b c d f g h k) ((e b c) (e b f) (e c f) (e f k) (e g h))))

; a sorted, duplicate-free findall, which, unlike setof/3, answers the empty list when there is nothing to collect.
(define-syntax-rule (set-of° t g xs) (fresh° (ys) (findall° t g ys) (is° xs (ys) (sort-uniq ys))))

(define-relation/p99 (ordered° x y a b)
  (or° (and° (test° (x y) (term<? x y)) (=° a x) (=° b y))
       (and° (test° (x y) (term<? y x)) (=° a y) (=° b x))))

; an item of the human-friendly form, an edge or an arc of kind `-` or `>`, with its label as a list of 0 or 1 element.
(define-relation/p99 (hf-item° item kind x y label)
  (cond°
    ((=° item (list x kind y)) (null° label))
    ((fresh° (l) (=° item `(,x ,kind ,y / ,l)) (=° label (list l))))))

(define-relation/p99 (hf-node° hf n)
  (fresh° (item)
    (member° item hf)
    (cond°
      ((test° (item) (not (pair? item))) (=° n item))
      ((fresh° (kind x y label) (hf-item° item kind x y label) (or° (=° n x) (=° n y)))))))

(define-relation/p99 (hf-edge° hf e)
  (fresh° (item kind x y label)
    (member° item hf)
    (hf-item° item kind x y label)
    (cond°
      ((=° kind '-) (fresh° (a b) (ordered° x y a b) (=° e `(e ,a ,b . ,label))))
      ((=° kind '>) (=° e `(a ,x ,y . ,label))))))

; `kind` is `graph` or `digraph`.
(define-relation/p99 (hf->term° kind hf g)
  (fresh° (ns es)
    (fresh° (n) (set-of° n (hf-node° hf n) ns))
    (fresh° (e) (set-of° e (hf-edge° hf e) es))
    (=° g (list kind ns es))))

(define-relation/p99 (edge->hf-item° e item)
  (fresh° (h x y label kind)
    (=° e `(,h ,x ,y . ,label))
    (cond° ((=° h 'e) (=° kind '-)) ((=° h 'a) (=° kind '>)))
    (hf-item° item kind x y label)))

(define-relation/p99 (term->hf° g hf)
  (fresh° (kind ns es items isolated)
    (=° g (list kind ns es))
    (maplist° edge->hf-item° es items)
    (fresh° (n) (findall° n (and° (member° n ns) (not° (edge-of° es n))) isolated))
    (append° items isolated hf)))

(define-relation/p99 (edge-of° es n)
  (fresh° (e h x y label) (member° e es) (=° e `(,h ,x ,y . ,label)) (or° (=° n x) (=° n y))))

; `y` is a successor of `x` in `g`, through an edge with the label as a list of 0 or 1 element.
(define-relation/p99 (adjacent° g x y label)
  (fresh° (ns es e)
    (cond°
      ((=° g `(graph ,ns ,es)) (member° e es) (or° (=° e `(e ,x ,y . ,label)) (=° e `(e ,y ,x . ,label))))
      ((=° g `(digraph ,ns ,es)) (member° e es) (=° e `(a ,x ,y . ,label))))))

(define-relation/p99 (neighbour-entry° y label entry)
  (cond°
    ((null° label) (=° entry y) (test° (y) (not (pair? y))))
    ((fresh° (l) (=° label (list l)) (=° entry `(,y / ,l))))))

(define-relation/p99 (neighbours° g x ys)
  (fresh° (entry) (set-of° entry (fresh° (y label) (adjacent° g x y label) (neighbour-entry° y label entry)) ys)))

(define-relation/p99 (term->adj° g adj)
  (fresh° (kind ns es)
    (=° g (list kind ns es))
    (maplist° (λ (x entry) (fresh° (ys) (=° entry `(n ,x ,ys)) (neighbours° g x ys))) ns adj)))

(define-relation/p99 (adj-edge° kind adj e)
  (fresh° (x ys entry y label)
    (member° `(n ,x ,ys) adj)
    (member° entry ys)
    (neighbour-entry° y label entry)
    (cond°
      ((=° kind 'graph) (test° (x y) (term<? x y)) (=° e `(e ,x ,y . ,label)))
      ((=° kind 'digraph) (=° e `(a ,x ,y . ,label))))))

; the adjacency-list form does not tell a graph from a digraph, so `kind` is given.
(define-relation/p99 (adj->term° kind adj g)
  (fresh° (ns es)
    (maplist° (λ (entry x) (fresh° (ys) (=° entry `(n ,x ,ys)))) adj ns)
    (fresh° (e) (set-of° e (adj-edge° kind adj e) es))
    (=° g (list kind ns es))))

(define-relation/p99 (path° g a b p) (path/visited° g a (list b) p))

; `visited` is an acyclic path that ends in b, extended at its front until it starts at `a`.
(define-relation/p99 (path/visited° g a visited p)
  (fresh° (front d)
    (cons° front d visited)
    (cond°
      ((=° front a) (=° p visited))
      ((fresh° (x label) (≠° front a) (adjacent° g x front label) (not-member° x visited) (path/visited° g a (cons x visited) p))))))

(define-relation/p99 (cycle° g a p)
  (fresh° (b label q n)
    (adjacent° g b a label)
    (path° g a b q)
    (length° q n)
    (test° (n) (> n 2))
    (append° q (list a) p)))

; the spanning trees, each generated once: the edges are taken in order, each kept or skipped, and an edge is
; kept only between two components; `comps` maps each node to its component.
(define-relation/p99 (s-tree° g t)
  (fresh° (ns es n k comps es*)
    (=° g `(graph ,ns ,es))
    (length° ns n)
    (is° k (n) (- n 1))
    (is° comps (ns) (map (λ (x) (cons x x)) ns))
    (s-tree/edges° es k comps es*)
    (=° t `(graph ,ns ,es*))))

(define (component comps x) (cdr (assoc x comps)))
(define (join-components comps x y)
  (let ((cx (component comps x)) (cy (component comps y)))
    (map (λ (p) (if (equal? (cdr p) cy) (cons (car p) cx) p)) comps)))

(define-relation/p99 (s-tree/edges° es k comps chosen)
  (cond°
    ((=° k 0) (null° chosen))
    ((fresh° (e d x y label comps1 k1 chosen*)
       (test° (k) (> k 0))
       (cons° e d es)
       (=° e `(e ,x ,y . ,label))
       (test° (comps x y) (not (equal? (component comps x) (component comps y))))
       (is° comps1 (comps x y) (join-components comps x y))
       (is° k1 (k) (- k 1))
       (cons° e chosen* chosen)
       (s-tree/edges° d k1 comps1 chosen*)))
    ((fresh° (e d)
       (test° (k) (> k 0))
       (cons° e d es)
       (test° (d k) (<= k (length d)))
       (s-tree/edges° d k comps chosen)))))

(define-relation/p99 (is-tree° g) (s-tree° g g))
(define-relation/p99 (is-connected° g) (once° (fresh° (t) (s-tree° g t))))

; Kirchhoff's matrix-tree theorem, an independent count of the spanning trees: a cofactor of the Laplacian.
(define (spanning-trees/kirchhoff g)
  (let* ((ns (cadr g)) (es (caddr g)) (n (length ns))
         (index (λ (x) (list-index (λ (y) (equal? x y)) ns)))
         (m (map (λ (i) (make-vector n 0)) (iota n))))
    (for-each (λ (e) (let ((i (index (cadr e))) (j (index (caddr e))))
                       (vector-set! (list-ref m i) i (+ 1 (vector-ref (list-ref m i) i)))
                       (vector-set! (list-ref m j) j (+ 1 (vector-ref (list-ref m j) j)))
                       (vector-set! (list-ref m i) j (- (vector-ref (list-ref m i) j) 1))
                       (vector-set! (list-ref m j) i (- (vector-ref (list-ref m j) i) 1))))
              es)
    (determinant (map (λ (row) (cdr (vector->list row))) (cdr m)))))

(define (determinant rows) ; by Gaussian elimination over the rationals
  (if (null? rows) 1
      (let1 (pivot (find (λ (r) (not (zero? (car r)))) rows))
        (if (not pivot) 0
            (let* ((rest (remove (λ (r) (eq? r pivot)) rows))
                   (sign (if (even? (list-index (λ (r) (eq? r pivot)) rows)) 1 -1))
                   (reduced (map (λ (r) (map (λ (a b) (- a (* b (/ (car r) (car pivot))))) (cdr r) (cdr pivot))) rest)))
              (* sign (car pivot) (determinant reduced)))))))

; Prim's algorithm: the tree grows from the first node by the lightest edge between a node in it and one outside.
(define-relation/p99 (ms-tree° g t sum)
  (fresh° (ns es n0 rest tes)
    (=° g `(graph ,ns ,es))
    (cons° n0 rest ns)
    (prim° es (list n0) rest '() tes)
    (=° t `(graph ,ns ,tes))
    (is° sum (tes) (apply + (map cadddr tes)))))

(define-relation/p99 (prim° es in out acc tes)
  (cond°
    ((null° out) (is° tes (acc) (sort/terms acc)))
    ((fresh° (cands best node in1 out1)
       (fresh° (e) (findall° e (fresh° (x y w) (member° e es) (=° e `(e ,x ,y ,w)) (crossing° x y in)) cands))
       (test° (cands) (pair? cands))
       (is° best (cands) (car (sort cands (λ (a b) (< (cadddr a) (cadddr b))))))
       (is° node (best in) (if (member (cadr best) in) (caddr best) (cadr best)))
       (is° in1 (in node) (cons node in))
       (is° out1 (out node) (delete node out))
       (prim° es in1 out1 (cons best acc) tes)))))

(define-relation/p99 (crossing° x y in)
  (or° (and° (member° x in) (not-member° y in))
       (and° (not-member° x in) (member° y in))))

; an isomorphism is an association list f, extended one node at a time and checked against the nodes already
; mapped, the open-ended list of the hint.
(define-relation/p99 (isomorphic° g1 g2 f)
  (fresh° (ns1 es1 ns2 es2)
    (=° g1 `(graph ,ns1 ,es1))
    (=° g2 `(graph ,ns2 ,es2))
    (test° (ns1 ns2 es1 es2) (and (= (length ns1) (length ns2)) (= (length es1) (length es2))))
    (iso/assign° ns1 ns2 es1 es2 '() f)))

(define (edge-in? es x y) (or (member `(e ,x ,y) es) (member `(e ,y ,x) es)))

(define-relation/p99 (iso/assign° todo avail es1 es2 f0 f)
  (cond°
    ((null° todo) (is° f (f0) (reverse f0)))
    ((fresh° (x d y avail1)
       (cons° x d todo)
       (select° y avail avail1)
       (test° (x y f0 es1 es2) (every (λ (p) (eq? (not (edge-in? es1 x (car p))) (not (edge-in? es2 y (cdr p))))) f0))
       (iso/assign° d avail1 es1 es2 (cons (cons x y) f0) f)))))

(define-relation/p99 (degree° g x d) (fresh° (ys) (neighbours° g x ys) (length° ys d)))

(define-relation/p99 (by-degree° g ns)
  (fresh° (kind nodes es pairs)
    (=° g (list kind nodes es))
    (fresh° (p) (findall° p (fresh° (x d) (member° x nodes) (degree° g x d) (=° p (cons d x))) pairs))
    (is° ns (pairs) (map cdr (sort pairs (λ (a b) (> (car a) (car b))))))))

; Welch-Powell: by decreasing degree, each pass gives the next color to every node left that has no neighbour of it.
(define-relation/p99 (paint° g coloring)
  (fresh° (ns c) (by-degree° g ns) (paint/color° g ns 1 '() c) (is° coloring (c) (sort/terms c))))

(define-relation/p99 (paint/color° g uncolored c acc coloring)
  (cond°
    ((null° uncolored) (=° coloring acc))
    ((fresh° (a d acc1 rest c1)
       (cons° a d uncolored)
       (paint/pass° g uncolored c acc acc1 rest)
       (is° c1 (c) (+ c 1))
       (paint/color° g rest c1 acc1 coloring)))))

(define-relation/p99 (paint/pass° g ns c acc acc1 rest)
  (cond°
    ((null° ns) (=° acc1 acc) (null° rest))
    ((fresh° (x d rest*)
       (cons° x d ns)
       (if° (fresh° (y) (adjacent° g x y '()) (member° (cons y c) acc))
            (and° (cons° x rest* rest) (paint/pass° g d c acc acc1 rest*))
            (paint/pass° g d c (cons (cons x c) acc) acc1 rest))))))

(define-relation/p99 (depth-first° g start seq)
  (fresh° (visited) (dfs° g (list start) '() visited) (my-reverse° visited seq)))

; `stack` holds the nodes still to visit, the next one first; `visited` the visited ones, the last one first.
(define-relation/p99 (dfs° g stack visited result)
  (cond°
    ((null° stack) (=° result visited))
    ((fresh° (x d) (cons° x d stack) (member° x visited) (dfs° g d visited result)))
    ((fresh° (x d ys stack1)
       (cons° x d stack)
       (not-member° x visited)
       (neighbours° g x ys)
       (append° ys d stack1)
       (dfs° g stack1 (cons x visited) result)))))

(define-relation/p99 (components° g cs)
  (fresh° (kind ns es) (=° g (list kind ns es)) (components/rest° g ns cs)))

(define-relation/p99 (components/rest° g ns cs)
  (cond°
    ((null° ns) (null° cs))
    ((fresh° (x d comp sorted rest cs*)
       (cons° x d ns)
       (depth-first° g x comp)
       (is° sorted (comp) (sort/terms comp))
       (is° rest (d comp) (remove (λ (n) (member n comp)) d))
       (cons° sorted cs* cs)
       (components/rest° g rest cs*)))))

; a graph is bipartite when its nodes take two colors with the ends of every edge apart: the edges are posted
; first as disequalities, and the colors are then chosen, so a wrong choice fails at once.
(define-relation/p99 (bipartite° g) (once° (fresh° (coloring) (two-coloring° g coloring))))

(define-relation/p99 (two-coloring° g coloring)
  (fresh° (kind ns es)
    (=° g (list kind ns es))
    (maplist° (λ (x p) (fresh° (c) (=° p (cons x c)))) ns coloring)
    (edges-apart° es coloring)
    (colors° coloring)))

(define-relation/p99 (edges-apart° es coloring)
  (cond°
    ((null° es))
    ((fresh° (e d x y cx cy rest)
       (cons° e d es)
       (=° e `(e ,x ,y . ,rest))
       (lookup° coloring x cx)
       (lookup° coloring y cy)
       (≠° cx cy)
       (edges-apart° d coloring)))))

(define-relation/p99 (colors° coloring)
  (cond°
    ((null° coloring))
    ((fresh° (x c d) (cons° (cons x c) d coloring) (or° (=° c 0) (=° c 1)) (colors° d)))))

; 7. Miscellaneous problems -------------------------------------------------------------------------------------

; a queen per column, its row chosen among those left and checked against the queens already placed.
(define-relation/p99 (queens° n qs)
  (fresh° (rows placed) (range° 1 n rows) (place-queens° rows '() placed) (my-reverse° placed qs)))

(define-relation/p99 (place-queens° rows placed qs)
  (cond°
    ((null° rows) (=° qs placed))
    ((fresh° (q rest) (select° q rows rest) (not-attacked° q placed 1) (place-queens° rest (cons q placed) qs)))))

(define-relation/p99 (not-attacked° q placed d)
  (cond°
    ((null° placed))
    ((fresh° (p rest d1)
       (cons° p rest placed)
       (test° (q p d) (not (= (abs (- q p)) d)))
       (is° d1 (d) (+ d 1))
       (not-attacked° q rest d1)))))

; generate-and-test literally: a permutation of the rows, then the test.
(define-relation/p99 (queens/generate-and-test° n qs)
  (fresh° (rows) (range° 1 n rows) (permutation° rows qs) (safe° qs)))

(define-relation/p99 (permutation° l p)
  (cond°
    ((null° l) (null° p))
    ((fresh° (x r p*) (select° x l r) (cons° x p* p) (permutation° r p*)))))

(define-relation/p99 (safe° qs)
  (cond°
    ((null° qs))
    ((fresh° (q d) (cons° q d qs) (not-attacked° q d 1) (safe° d)))))

; x ranges over the list `l` in its order: the next element is tried only when `g` fails for this one, which is
; Prolog's depth-first order for the first solution.
(define-relation/p99 (in-order° x l g)
  (fresh° (a d) (cons° a d l) (if° (and° (=° x a) g) ✓° (in-order° x d g))))

(define knight-moves '((1 2) (2 1) (2 -1) (1 -2) (-1 -2) (-2 -1) (-2 1) (-1 2)))
(define (knight-jumps n p)
  (filter-map (λ (m) (let ((u (+ (car p) (car m))) (v (+ (caddr p) (cadr m)))) (and (<= 1 u n) (<= 1 v n) (list u '/ v))))
              knight-moves))

(define-relation/p99 (jump° n p q)
  (fresh° (x y u v dx dy)
    (=° p `(,x / ,y))
    (member° (list dx dy) knight-moves)
    (is° u (x dx) (+ x dx))
    (is° v (y dy) (+ y dy))
    (test° (u v n) (and (<= 1 u n) (<= 1 v n)))
    (=° q `(,u / ,v))))

; the squares to jump to, those with fewer onward jumps first (Warnsdorff's rule).
(define (warnsdorff n p visited)
  (let* ((free (λ (q) (not (member q visited))))
         (cands (filter free (knight-jumps n p))))
    (map cdr (sort (map (λ (q) (cons (length (filter free (knight-jumps n q))) q)) cands) (λ (a b) (< (car a) (car b)))))))

(define-relation/p99 (knights° n start tour)
  (fresh° (visited) (knights/from° n 1 (list start) visited) (my-reverse° visited tour)))

(define-relation/p99 (knights/from° n k visited tour)
  (cond°
    ((test° (n k) (= k (* n n))) (=° tour visited))
    ((fresh° (p d cands q k1)
       (test° (n k) (< k (* n n)))
       (cons° p d visited)
       (is° cands (n p visited) (warnsdorff n p visited))
       (is° k1 (k) (+ k 1))
       (in-order° q cands (knights/from° n k1 (cons q visited) tour))))))

; a numbering gives the nodes the numbers 1..N and each edge the difference of its ends, all different: the nodes
; are numbered in the order given, and an edge is checked as soon as both its ends are numbered.
(define-relation/p99 (von-koch° nodes edges numbering)
  (fresh° (n ns f)
    (length° nodes n)
    (range° 1 n ns)
    (koch/assign° nodes ns edges '() '() f)
    (is° numbering (f) (reverse f))))

(define-relation/p99 (koch/assign° todo avail edges f0 diffs f)
  (cond°
    ((null° todo) (=° f f0))
    ((fresh° (x d k)
       (cons° x d todo)
       (in-order° k avail
         (fresh° (avail1 f1 new diffs1)
           (is° avail1 (avail k) (delete k avail))
           (is° f1 (f0 x k) (cons (cons x k) f0))
           (is° new (edges f1 x) (filter-map (λ (e) (let ((a (assoc (car e) f1)) (b (assoc (cadr e) f1)))
                                                     (and a b (member x e) (abs (- (cdr a) (cdr b))))))
                                             edges))
           (test° (new diffs) (and (equal? new (delete-duplicates new)) (not (any (λ (k) (memv k diffs)) new))))
           (is° diffs1 (new diffs) (append new diffs))
           (koch/assign° d avail1 edges f1 diffs1 f)))))))

(define (apply-op op a b) (case op ((+) (+ a b)) ((-) (- a b)) ((*) (* a b)) ((/) (/ a b))))

; `t` is a term over the numbers `ns`, in their order, and `v` its value.
(define-relation/p99 (term° ns t v)
  (cond°
    ((fresh° (n) (=° ns (list n)) (=° t n) (=° v n)))
    ((fresh° (l r a d b e lt rt lv rv op)
       (append° l r ns)
       (cons° a d l)
       (cons° b e r)
       (term° l lt lv)
       (term° r rt rv)
       (member° op '(+ - * /))
       (test° (op rv) (not (and (eq? op '/) (zero? rv))))
       (is° v (op lv rv) (apply-op op lv rv))
       (=° t (list op lt rt))))))

(define-relation/p99 (equation° ns eq)
  (fresh° (l r a d b e lt rt v)
    (append° l r ns)
    (cons° a d l)
    (cons° b e r)
    (term° l lt v)
    (term° r rt v)
    (=° eq `(= ,lt ,rt))))

(define (infix t)
  (cond ((number? t) (number->string t))
        ((eq? (car t) '=) (string-append (infix (cadr t)) " = " (infix (caddr t))))
        (else (string-append "(" (infix (cadr t)) (symbol->string (car t)) (infix (caddr t)) ")"))))

; the labelled k-regular graphs on the nodes 1..n: each node in turn takes its missing neighbours among the later
; nodes that still have room.
(define-relation/p99 (regular° n k g)
  (fresh° (ns es deg)
    (range° 1 n ns)
    (is° deg (ns) (map (λ (x) (cons x 0)) ns))
    (regular/from° ns k deg '() es)
    (=° g `(graph ,ns ,es))))

(define-relation/p99 (regular/from° ns k deg acc es)
  (cond°
    ((null° ns) (=° es acc))
    ((fresh° (x d need cands chosen deg1 acc1)
       (cons° x d ns)
       (is° need (k deg x) (- k (cdr (assv x deg))))
       (is° cands (d deg k) (filter (λ (y) (< (cdr (assv y deg)) k)) d))
       (combination° need cands chosen)
       (is° deg1 (deg chosen) (map (λ (p) (if (memv (car p) chosen) (cons (car p) (+ 1 (cdr p))) p)) deg))
       (is° acc1 (acc x chosen) (append acc (map (λ (y) `(e ,x ,y)) chosen)))
       (regular/from° d k deg1 acc1 es)))))

; the graphs up to isomorphism: each is kept unless it is isomorphic to one kept before.
(define (non-isomorphic gs)
  (fold (λ (g kept) (if (any (λ (h) (pair? (run 1 (f) (isomorphic° h g f)))) kept) kept (append kept (list g)))) '() gs))

(define-relation/p99 (digit-word° d w)
  (member° (list d w) '((0 "zero") (1 "one") (2 "two") (3 "three") (4 "four") (5 "five") (6 "six") (7 "seven") (8 "eight") (9 "nine"))))

(define-relation/p99 (full-words° n s)
  (fresh° (ds ws)
    (is° ds (n) (map (λ (c) (- (char->integer c) (char->integer #\0))) (string->list (number->string n))))
    (maplist° digit-word° ds ws)
    (is° s (ws) (string-intersperse ws "-"))))

(define (symbol-char c) (string-ref (symbol->string c) 0))

(define-relation/p99 (letter° c) (test° (c) (char-alphabetic? (symbol-char c))))
(define-relation/p99 (letter-or-digit° c) (test° (c) (or (char-alphabetic? (symbol-char c)) (char-numeric? (symbol-char c)))))

; <identifier> ::= <letter> <rest>, <rest> ::= <empty> | '_' <alnum> <rest> | <alnum> <rest>: the loop of the
; railroad chart, around an optional underscore, became the recursion of <rest>.
(define-relation/p99 (identifier° s)
  (fresh° (c d) (cons° c d s) (letter° c) (identifier-rest° d)))

(define-relation/p99 (identifier-rest° s)
  (cond°
    ((null° s))
    ((fresh° (c d) (cons° '_ (cons c d) s) (letter-or-digit° c) (identifier-rest° d)))
    ((fresh° (c d) (cons° c d s) (≠° c '_) (letter-or-digit° c) (identifier-rest° d)))))

; a puzzle is a list of nine rows, 0 for an empty spot. Every pair of spots that share a row, a column or a
; square is posted as a disequality, then the spots are filled in order with the digits.
(define (sudoku-peers)
  (let1 (cells (append-map (λ (r) (map (λ (c) (cons r c)) (iota 9))) (iota 9)))
    (filter-map (λ (pair)
                  (let ((a (car pair)) (b (cadr pair)))
                    (and (or (= (car a) (car b)) (= (cdr a) (cdr b))
                             (and (= (quotient (car a) 3) (quotient (car b) 3)) (= (quotient (cdr a) 3) (quotient (cdr b) 3))))
                         (list (+ (* 9 (car a)) (cdr a)) (+ (* 9 (car b)) (cdr b))))))
                (append-map (λ (i) (map (λ (j) (list (list-ref cells i) (list-ref cells j))) (iota (- 80 i) (+ i 1)))) (iota 81)))))

(define (chop l n) (if (null? l) '() (cons (take l n) (chop (drop l n) n))))

(define-relation/p99 (sudoku° puzzle solution)
  (fresh° (cells)
    (fresh-list° 81 cells)
    (maplist° given° (concatenate puzzle) cells)
    (all-distinct° (sudoku-peers) cells)
    (label-cells° cells)
    (is° solution (cells) (chop cells 9))))

(define-relation/p99 (fresh-list° n l)
  (cond°
    ((=° n 0) (null° l))
    ((fresh° (a d n1) (test° (n) (> n 0)) (cons° a d l) (is° n1 (n) (- n 1)) (fresh-list° n1 d)))))

(define-relation/p99 (given° d c)
  (cond° ((=° d 0)) ((test° (d) (> d 0)) (=° c d))))

(define-relation/p99 (all-distinct° pairs cells)
  (cond°
    ((null° pairs))
    ((fresh° (i j d) (cons° (list i j) d pairs) (project° ((i i) (j j) (cells cells)) (≠° (list-ref cells i) (list-ref cells j))) (all-distinct° d cells)))))

(define-relation/p99 (label-cells° cells)
  (cond°
    ((null° cells))
    ((fresh° (c d) (cons° c d cells) (in-order° c '(1 2 3 4 5 6 7 8 9) (label-cells° d))))))


; a line of a nonogram is a list of `x` (occupied) and `_` (free) cells, of a length fixed beforehand, and `clues`
; the lengths of its blocks.
(define-relation/p99 (line° clues cells)
  (cond°
    ((null° clues) (blanks° cells))
    ((fresh° (d) (cons° '_ d cells) (line° clues d)))
    ((fresh° (k ks rest)
       (cons° k ks clues)
       (block° k cells rest)
       (cond°
         ((null° ks) (blanks° rest))
         ((fresh° (a d r) (cons° a d ks) (cons° '_ r rest) (line° ks r))))))))

(define-relation/p99 (block° k cells rest)
  (cond°
    ((=° k 0) (=° rest cells))
    ((fresh° (d k1) (test° (k) (> k 0)) (cons° 'x d cells) (is° k1 (k) (- k 1)) (block° k1 d rest)))))

(define-relation/p99 (blanks° cells)
  (cond°
    ((null° cells))
    ((fresh° (d) (cons° '_ d cells) (blanks° d)))))

(define (transpose rows) (apply map list rows))

; the rows and the columns share the cells; the lines with fewer ways to fill them come first, as Hett's hint for
; the crossword suggests.
(define-relation/p99 (nonogram° row-clues col-clues grid)
  (fresh° (cells lines)
    (fresh-list° (* (length row-clues) (length col-clues)) cells)
    (is° grid (cells) (chop cells (length col-clues)))
    (is° lines (grid) (sort (map (λ (clues line) (list (count* (q) (fresh° (l) (fresh-list° (length line) l) (line° clues l))) clues line))
                                 (append row-clues col-clues) (append grid (transpose grid)))
                            (λ (a b) (< (car a) (car b)))))
    (lines° lines)))

(define-relation/p99 (lines° lines)
  (cond°
    ((null° lines))
    ((fresh° (n clues line d) (cons° (list n clues line) d lines) (line° clues line) (lines° d)))))

(define (nonogram-picture grid) (map (λ (row) (apply string-append (map (λ (c) (if (eq? c 'x) "X" "_")) row))) grid))

; a crossword framework is a list of strings: `.` an empty spot, a letter a given one, a space a black square. A
; site is a maximal horizontal or vertical run of at least two spots; the spots are fresh variables shared by the
; sites that cross there.
(define (framework->grid lines vars)
  (map (λ (line) (map (λ (c) (cond ((char=? c #\.) (let1 (v (car vars)) (set! vars (cdr vars)) v))
                                   ((char=? c #\space) #f)
                                   (else (string->symbol (string c)))))
                      (string->list line)))
       lines))

(define (runs row)
  (let loop ((row row) (run '()) (acc '()))
    (let1 (close (λ () (if (>= (length run) 2) (cons (reverse run) acc) acc)))
      (cond ((null? row) (reverse (close)))
            ((car row) (loop (cdr row) (cons (car row) run) acc))
            (else (loop (cdr row) '() (close)))))))

(define (sites grid)
  (let* ((width (apply max (map length grid)))
         (padded (map (λ (row) (append row (make-list (- width (length row)) #f))) grid)))
    (append (append-map runs padded) (append-map runs (transpose padded)))))

; the format of p99a.dat to p99d.dat, as read_lines/2 of p99-readfile.pl and separate/3 of the solution read it:
; the words one per line, an empty line, the framework; the empty lines at the end are dropped.
(define (read-crossword path)
  (let* ((lines (map (λ (l) (string-chomp l "\r")) (with-input-from-file path read-lines)))
         (words (let loop ((l lines) (acc '())) (if (string=? (car l) "") (reverse acc) (loop (cdr l) (cons (car l) acc)))))
         (framework (cdr (drop-while (λ (l) (not (string=? l ""))) lines))))
    (list words (reverse (drop-while (λ (l) (string=? l "")) (reverse framework))))))

; each way to take one element out of `l`, as the pair of the element and the rest.
(define (choices l)
  (let loop ((before '()) (l l) (acc '()))
    (if (null? l)
        (reverse acc)
        (loop (cons (car l) before) (cdr l) (cons (cons (car l) (append-reverse before (cdr l))) acc)))))

; a word fits a site of its length whose letters, where they are already placed, are the word's.
(define (fits? site word)
  (and (= (length site) (length word)) (every (λ (c l) (or (not (symbol? c)) (eq? c l))) site word)))

; the site that the fewest words fit, the other sites and those words each paired with the remaining ones; #f
; when no word fits some site.
(define (most-constrained sites words)
  (let loop ((ss sites) (best #f) (best-n #f))
    (if (null? ss)
        best
        (let* ((s (car ss))
               (fit (filter (λ (c) (fits? s (car c))) (choices words)))
               (n (length fit)))
          (cond ((zero? n) #f)
                ((or (not best-n) (< n best-n)) (loop (cdr ss) (list s (delete s sites eq?) fit) n))
                (else (loop (cdr ss) best best-n)))))))

(define-relation/p99 (crossword° words framework solution)
  (fresh° (n vars grid ss ws)
    (is° n (framework) (apply + (map (λ (line) (length (filter (λ (c) (char=? c #\.)) (string->list line)))) framework)))
    (fresh-list° n vars)
    (is° grid (framework vars) (framework->grid framework vars))
    (is° ss (grid) (sites grid))
    (is° ws (words) (map chars words))
    (fill° ss ws)
    (is° solution (grid) (map (λ (row) (apply string-append (map (λ (c) (if c (symbol->string c) " ")) row))) grid))))

; every site takes a word of its own, and every word is placed: the next site is the one that the fewest words
; fit, given the letters placed so far, and its words are tried depth-first.
(define-relation/p99 (fill° sites words)
  (cond°
    ((null° sites) (null° words))
    ((fresh° (a d pick s rest cands c)
       (cons° a d sites)
       (is° pick (sites words) (most-constrained sites words))
       (=° pick (list s rest cands))
       (in-order° c cands (fresh° (w ws) (=° c (cons w ws)) (=° s w) (fill° rest ws)))))))


(define-suite microkanren-p99-suite

  ((test/P01 _)
   (⊦= '(d) (run* (x) (my-last° x '(a b c d))))
   (⊦= '((d) (α d) (α β d)) (run 3 (l) (my-last° 'd l)))
   (p99 "P01 (*)"
        '("Find the last element of a list." (code/pre "?- my_last(X,[a,b,c,d]).\nX = d"))
        '("The two clauses of " (code/inline "my_last/2") " are the two disjuncts of " (code/inline "or°") "; since no "
          "builtin is involved the relation also runs backwards and enumerates the lists that end with " (code/inline "d") ".")
        '("A one-element list " (code/inline "[X]") " is " (code/inline "(list x)") ", " (code/inline "[_|L]") " is a "
          (code/inline "cons°") " on a fresh head.")
        '(my-last°)))

  ((test/P02 _)
   (⊦= '(c) (run* (x) (last-but-one° x '(a b c d))))
   (⊦= '() (run* (x) (last-but-one° x '(a))))
   (p99 "P02 (*)"
        '("Find the last but one element of a list." (br) "(zweitletztes Element, l'avant-dernier élément)")
        '("A list with fewer than two elements has no last but one element, so the relation fails on it.")
        '("As " (code/inline "my-last°") ", with the base case " (code/inline "[X,_]") ".")
        '(last-but-one°)))

  ((test/P03 _)
   (⊦= '(c) (run* (x) (element-at° x '(a b c d e) 3)))
   (⊦= '((a 1) (b 2) (c 3)) (as-set (run* (q) (fresh° (x k) (element-at° x '(a b c) k) (=° q (list x k))))))
   (p99 "P03 (*)"
        '("Find the K'th element of a list." (br) "The first element in the list is number 1."
          (code/pre "?- element_at(X,[a,b,c,d,e],3).\nX = c"))
        '("The index is computed after the recursive call, so the flow " (code/inline "(?,+,-)") " works too: "
          "the second query enumerates every element with its position.")
        '((code/inline "K1 is K - 1") " becomes " (code/inline "(is° k (k1) (+ k1 1))") ", written in the direction "
          "that keeps every projected variable ground.")
        '(element-at°)))

  ((test/P04 _)
   (⊦= '(4) (run* (n) (length° '(a b c d) n)))
   (⊦= (list (build-num 4)) (run 1 (n) (length/numeral° '(a b c d) n)))
   (⊦= '((α β γ)) (run* (l) (length/numeral° l (build-num 3))))
   (p99 "P04 (*)"
        '("Find the number of elements of a list.")
        '("Prolog's " (code/inline "is/2") " computes in one direction only, as " (code/inline "length°") " does. "
          "Counting with the binary numerals of " (code/inline "(aux kanren arith)") " instead, "
          (code/inline "length/numeral°") " also builds the list of a given length. Given the list instead, "
          (code/inline "plus°") " starts on two open numerals and enumerates every pair of them, so the forward "
          "query takes the first answer only: asking for a second one does not end.")
        '((code/inline "N is M + 1") " is " (code/inline "(is° n (m) (+ m 1))") " or, relationally, "
          (code/inline "(plus° m '(1) n)") " on little-endian bit lists, where " (code/inline "(build-num 4)")
          " is " (code/inline "(0 0 1)") ".")
        '(length° length/numeral°)))

  ((test/P05 _)
   (⊦= '((d c b a)) (run* (r) (my-reverse° '(a b c d) r)))
   (⊦= '(()) (run* (r) (my-reverse° '() r)))
   (p99 "P05 (*)"
        '("Reverse a list.")
        '("The accumulator version, linear in the length of the list.")
        '("The accumulator is an extra argument of " (code/inline "reverse/acc°") ", consed onto as the list is "
          "walked, exactly as in " (code/inline "reverse(L,R) :- rev(L,[],R).") )
        '(my-reverse° reverse/acc°)))

  ((test/P06 _)
   (⊦= '(α) (run* (q) (palindrome° '(x a m a x))))
   (⊦= '() (run* (q) (palindrome° '(x a m a))))
   (⊦= '(() (α) (α α) (α β α)) (run 4 (l) (palindrome° l)))
   (p99 "P06 (*)"
        '("Find out whether a list is a palindrome." (br) "A palindrome can be read forward or backward; e.g. [x,a,m,a,x].")
        '("A palindrome is its own reverse. Run on a fresh list, the same relation generates the palindromes by "
          "length, with as many distinct variables as the shape requires.")
        '((code/inline "palindrome(L) :- reverse(L,L).") " carries over verbatim; a success is the answer "
          (code/inline "α") ", the variable " (code/inline "q") " that nothing constrains.")
        '(palindrome°)))

  ((test/P07 _)
   (⊦= '((a b c d e)) (run* (f) (my-flatten° '(a (b (c d) e)) f)))
   (⊦= '((a b)) (run* (f) (my-flatten° '(a () (b)) f)))
   (p99 "P07 (**)"
        '("Flatten a nested list structure." (br)
          "Transform a list, possibly holding lists as elements into a `flat' list by replacing each list with its elements (recursively)."
          (code/pre "?- my_flatten([a, [b, [c, d], e]], X).\nX = [a, b, c, d, e]")
          "Hint: Use the predefined predicates is_list/1 and append/3")
        '("The empty list is a list, so it flattens to nothing, as with " (code/inline "is_list/1") ".")
        '("A list splits on its head and tail and the two flattenings are appended; " (code/inline "\\+ is_list(X)")
          " is a " (code/inline "test°") " on the projected term.")
        '(my-flatten°)))

  ((test/P08 _)
   (⊦= '((a b c a d e)) (run* (c) (compress° '(a a a a b c c a a d e e e e) c)))
   (p99 "P08 (**)"
        '("Eliminate consecutive duplicates of list elements." (br)
          "If a list contains repeated elements they should be replaced with a single copy of the element. The order of the elements should not be changed."
          (code/pre "?- compress([a,a,a,a,b,c,c,a,a,d,e,e,e,e],X).\nX = [a,b,c,a,d,e]"))
        '("The clause for two different neighbours needs " (code/inline "X \\= Y") ", which is a constraint here "
          "and not a test: it holds whatever the order in which the variables get bound.")
        '((code/inline "\\=") " is " (code/inline "≠°") "; the three Prolog clauses become the lines of "
          (code/inline "cond°") ", none of which overlaps another, so no cut is needed.")
        '(compress°)))

  ((test/P09 _)
   (⊦= '(((a a a a) (b) (c c) (a a) (d) (e e e e))) (run* (p) (pack° '(a a a a b c c a a d e e e e) p)))
   (⊦= '((a a b)) (run* (l) (pack° l '((a a) (b)))))
   (⊦= '() (run* (l) (pack° l '((a) (a)))))
   (p99 "P09 (**)"
        '("Pack consecutive duplicates of list elements into sublists." (br)
          "If a list contains repeated elements they should be placed in separate sublists."
          (code/pre "?- pack([a,a,a,a,b,c,c,a,a,d,e,e,e,e],X).\nX = [[a,a,a,a],[b],[c,c],[a,a],[d],[e,e,e,e]]"))
        '("Because " (code/inline "≠°") " is a constraint, " (code/inline "pack°") " also unpacks: given the packs it "
          "rebuilds the list, and it refuses two neighbouring packs of the same element.")
        '((code/inline "transfer/4") " of the classic solution splits the run of the first element from the rest, "
          "with the disequality guarding the end of the run.")
        '(pack° transfer°)))

  ((test/P10 _)
   (⊦= '(((4 a) (1 b) (2 c) (2 a) (1 d) (4 e))) (run* (e) (encode° '(a a a a b c c a a d e e e e) e)))
   (p99 "P10 (*)"
        '("Run-length encoding of a list." (br)
          "Use the result of problem P09 to implement the so-called run-length encoding data compression method. "
          "Consecutive duplicates of elements are encoded as terms [N,E] where N is the number of duplicates of the element E."
          (code/pre "?- encode([a,a,a,a,b,c,c,a,a,d,e,e,e,e],X).\nX = [[4,a],[1,b],[2,c],[2,a],[1,d][4,e]]"))
        '("The page's answer misses a comma between " (code/inline "[1,d]") " and " (code/inline "[4,e]") ".")
        '("The packs of P09 are mapped with " (code/inline "maplist°") ", a relation over a relation.")
        '(encode° run->pair° maplist°)))

  ((test/P11 _)
   (⊦= '(((4 a) b (2 c) (2 a) d (4 e))) (run* (e) (encode-modified° '(a a a a b c c a a d e e e e) e)))
   (p99 "P11 (*)"
        '("Modified run-length encoding." (br)
          "Modify the result of problem P10 in such a way that if an element has no duplicates it is simply copied into "
          "the result list. Only elements with duplicates are transferred as [N,E] terms."
          (code/pre "?- encode_modified([a,a,a,a,b,c,c,a,a,d,e,e,e,e],X).\nX = [[4,a],b,[2,c],[2,a],d,[4,e]]"))
        '("Each pair is simplified on its own, so this is P10 followed by one more " (code/inline "maplist°") ".")
        '("The two cases of " (code/inline "simplify°") " test the count, which is ground.")
        '(encode-modified° simplify°)))

  ((test/P12 _)
   (⊦= '((a a a a b c c a a d e e e e)) (run* (l) (decode° '((4 a) b (2 c) (2 a) d (4 e)) l)))
   (⊦= '((a a a a b c c a a d e e e e))
       (run* (l) (fresh° (e) (encode-modified° '(a a a a b c c a a d e e e e) e) (decode° e l))))
   (p99 "P12 (**)"
        '("Decode a run-length encoded list." (br)
          "Given a run-length code list generated as specified in problem P11. Construct its uncompressed version.")
        '("Decoding the encoding of P11 gives the list back.")
        '("An item " (code/inline "[N,X]") " expands to N copies of X through " (code/inline "repeat°")
          ", any other item to itself.")
        '(decode° expand° repeat°)))

  ((test/P13 _)
   (⊦= '(((4 a) b (2 c) (2 a) d (4 e))) (run* (e) (encode-direct° '(a a a a b c c a a d e e e e) e)))
   (p99 "P13 (**)"
        '("Run-length encoding of a list (direct solution)." (br)
          "Implement the so-called run-length encoding data compression method directly. I.e. don't explicitly create "
          "the sublists containing the duplicates, as in problem P09, but only count them. As in problem P11, simplify "
          "the result list by replacing the singleton terms [1,X] by X."
          (code/pre "?- encode_direct([a,a,a,a,b,c,c,a,a,d,e,e,e,e],X).\nX = [[4,a],b,[2,c],[2,a],d,[4,e]]"))
        '("The same answer as P11, with no intermediate packs.")
        '((code/inline "count°") " threads the counter as an accumulator, stopping where " (code/inline "≠°")
          " says that the run ends.")
        '(encode-direct° count°)))

  ((test/P14 _)
   (⊦= '((a a b b c c c c d d)) (run* (d) (dupli° '(a b c c d) d)))
   (⊦= '((a b)) (run* (l) (dupli° l '(a a b b))))
   (⊦= '() (run* (l) (dupli° l '(a b))))
   (p99 "P14 (*)"
        '("Duplicate the elements of a list." (code/pre "?- dupli([a,b,c,c,d],X).\nX = [a,a,b,b,c,c,c,c,d,d]"))
        '("A pure relation, so it also halves a list of pairs, and fails on a list that is not one.")
        '("The head pattern " (code/inline "[X,X|Ys]") " is the quasiquoted " (code/inline "`(,a ,a . ,d*)") ".")
        '(dupli°)))

  ((test/P15 _)
   (⊦= '((a a a b b b c c c)) (run* (d) (dupli/n° '(a b c) 3 d)))
   (⊦= '((() ()) ((α) (α α α)) ((α β) (α α α β β β))) (run 3 (q) (fresh° (x y) (dupli/n° x 3 y) (=° q (list x y)))))
   (p99 "P15 (**)"
        '("Duplicate the elements of a list a given number of times."
          (code/pre "?- dupli([a,b,c],3,X).\nX = [a,a,a,b,b,b,c,c,c]\n\nWhat are the results of the goal:\n\n?- dupli(X,3,Y).")
          )
        '("The question has infinitely many answers, one for each length of X, each with Y made of three copies of "
          "each element; the second query lists the first three.")
        '("The count is decremented with " (code/inline "is°") ", so it must be given; the copies of one element are "
          "appended in front of the rest.")
        '(dupli/n° repeat°)))

  ((test/P16 _)
   (⊦= '((a b d e g h k)) (run* (r) (drop° '(a b c d e f g h i k) 3 r)))
   (p99 "P16 (**)"
        '("Drop every N'th element from a list." (code/pre "?- drop([a,b,c,d,e,f,g,h,i,k],3,X).\nX = [a,b,d,e,g,h,k]"))
        '("A counter goes from 1 to N and restarts.")
        '("The extra argument of " (code/inline "drop/k°") " is the counter, compared with " (code/inline "=°")
          " and " (code/inline "test°") ".")
        '(drop° drop/k°)))

  ((test/P17 _)
   (⊦= '(((a b c) (d e f g h i k))) (run* (q) (fresh° (l1 l2) (split° '(a b c d e f g h i k) 3 l1 l2) (=° q (list l1 l2)))))
   (⊦= '((x y z)) (run* (l) (split° l 2 '(x y) '(z))))
   (p99 "P17 (*)"
        '("Split a list into two parts; the length of the first part is given." (br) "Do not use any predefined predicates."
          (code/pre "?- split([a,b,c,d,e,f,g,h,i,k],3,L1,L2).\nL1 = [a,b,c]\nL2 = [d,e,f,g,h,i,k]"))
        '("With the length given, the relation also joins the two parts.")
        '("Only " (code/inline "cons°") ", " (code/inline "=°") " and the decrement are used.")
        '(split°)))

  ((test/P18 _)
   (⊦= '((c d e f g)) (run* (s) (slice° '(a b c d e f g h i k) 3 7 s)))
   (p99 "P18 (**)"
        '("Extract a slice from a list." (br)
          "Given two indices, I and K, the slice is the list containing the elements between the I'th and K'th element "
          "of the original list (both limits included). Start counting the elements with 1."
          (code/pre "?- slice([a,b,c,d,e,f,g,h,i,k],3,7,L).\nX = [c,d,e,f,g]"))
        '("The page names the answer X for the query's L.")
        '("Two splits of P17: drop the first I-1 elements, then keep K-I+1.")
        '(slice°)))

  ((test/P19 _)
   (⊦= '((d e f g h a b c)) (run* (r) (rotate° '(a b c d e f g h) 3 r)))
   (⊦= '((g h a b c d e f)) (run* (r) (rotate° '(a b c d e f g h) -2 r)))
   (p99 "P19 (**)"
        '("Rotate a list N places to the left."
          (code/pre "?- rotate([a,b,c,d,e,f,g,h],3,X).\nX = [d,e,f,g,h,a,b,c]\n\n?- rotate([a,b,c,d,e,f,g,h],-2,X).\nX = [g,h,a,b,c,d,e,f]")
          "Hint: Use the predefined predicates length/2 and append/3, as well as the result of problem P17.")
        '("Rotating by -2 is rotating by 6 on a list of 8.")
        '("The amount is reduced with Scheme's " (code/inline "modulo") ", which is never negative for a positive "
          "divisor, then P17 splits and " (code/inline "append°") " joins the parts the other way round.")
        '(rotate°)))

  ((test/P20 _)
   (⊦= '((b (a c d))) (run* (q) (fresh° (x r) (remove-at° x '(a b c d) 2 r) (=° q (list x r)))))
   (p99 "P20 (*)"
        '("Remove the K'th element from a list." (code/pre "?- remove_at(X,[a,b,c,d],2,R).\nX = b\nR = [a,c,d]"))
        '("With K given the relation runs in either direction between the list and the rest, which P21 uses.")
        '("The recursion decrements K, the only argument that must be ground.")
        '(remove-at°)))

  ((test/P21 _)
   (⊦= '((a alfa b c d)) (run* (l) (insert-at° 'alfa '(a b c d) 2 l)))
   (p99 "P21 (*)"
        '("Insert an element at a given position into a list." (code/pre "?- insert_at(alfa,[a,b,c,d],2,L).\nL = [a,alfa,b,c,d]"))
        '("Inserting is removing backwards.")
        '((code/inline "insert_at(X,L,K,R) :- remove_at(X,R,K,L).") " carries over unchanged.")
        '(insert-at°)))

  ((test/P22 _)
   (⊦= '((4 5 6 7 8 9)) (run* (l) (range° 4 9 l)))
   (⊦= '() (run* (l) (range° 9 4 l)))
   (p99 "P22 (*)"
        '("Create a list containing all integers within a given range." (code/pre "?- range(4,9,L).\nL = [4,5,6,7,8,9]"))
        '("An empty range fails, as in the classic solution.")
        '("A comparison and an increment per element.")
        '(range°)))

  ((test/P23 _)
   (let1 (r (car (run* (l) (rnd-select° '(a b c d e f g h) 3 l))))
     (⊦= 3 (length r))
     (⊦= r (delete-duplicates r))
     (⊨ (every (λ (x) (and (memq x '(a b c d e f g h)) #t)) r)))
   (p99 "P23 (**)"
        '("Extract a given number of randomly selected elements from a list." (br)
          "The selected items shall be put into a result list." (code/pre "?- rnd_select([a,b,c,d,e,f,g,h],3,L).\nL = [e,d,a]")
          "Hint: Use the built-in random number generator random/2 and the result of problem P20.")
        '("The answer is random, so the test checks its properties: three distinct elements of the list.")
        '((code/inline "random/2") " is CHICKEN's " (code/inline "pseudo-random-integer") " inside " (code/inline "is°")
          ", and the drawn element is removed with P20.")
        '(rnd-select°)))

  ((test/P24 _)
   (let1 (l (car (run* (l) (lotto° 6 49 l))))
     (⊦= 6 (length l))
     (⊦= l (delete-duplicates l))
     (⊨ (every (λ (n) (<= 1 n 49)) l)))
   (p99 "P24 (*)"
        '("Lotto: Draw N different random numbers from the set 1..M." (br)
          "The selected numbers shall be put into a result list." (code/pre "?- rnd_select(6,49,L).\nL = [23,1,17,33,21,37]")
          "Hint: Combine the solutions of problems P22 and P23.")
        '("The page calls the predicate " (code/inline "rnd_select/3") ", the name of P23, which has the same arity; "
          "it is " (code/inline "lotto°") " here.")
        '("P22 makes the set, P23 draws from it.")
        '(lotto°)))

  ((test/P25 _)
   (let1 (p (car (run* (p) (rnd-permu° '(a b c d e f) p))))
     (⊦= '(a b c d e f) (sort/terms p)))
   (p99 "P25 (*)"
        '("Generate a random permutation of the elements of a list." (code/pre "?- rnd_permu([a,b,c,d,e,f],L).\nL = [b,a,d,c,e,f]")
          "Hint: Use the solution of problem P23.")
        '("The test checks that the answer sorts back to the list.")
        '("Selecting as many random elements as the list has.")
        '(rnd-permu°)))

  ((test/P26 _)
   (let1 (cs (run* (c) (combination° 3 '(a b c d e f) c)))
     (⊦= 20 (length cs))
     (⊦= '((a b c) (a b d) (a b e)) (take (as-set cs) 3)))
   (⊦= 220 (count* (c) (combination° 3 '(p1 p2 p3 p4 p5 p6 p7 p8 p9 p10 p11 p12) c)))
   (p99 "P26 (**)"
        '("Generate the combinations of K distinct objects chosen from the N elements of a list" (br)
          "In how many ways can a committee of 3 be chosen from a group of 12 people? We all know that there are "
          "C(12,3) = 220 possibilities (C(N,K) denotes the well-known binomial coefficients). For pure mathematicians, "
          "this result may be great. But we want to really generate all the possibilities (via backtracking)."
          (code/pre "?- combination(3,[a,b,c,d,e,f],L).\nL = [a,b,c] ;\nL = [a,b,d] ;\nL = [a,b,e] ;\n..."))
        '("All 220 committees are generated. The answers come by fair interleaving rather than by backtracking, so "
          "the order of the page is the order of the sorted set.")
        '("Either the head is chosen and K-1 more come from the tail, or K come from the tail, which is tried only "
          "when the tail is long enough: without that test the search keeps descending into tails too short to "
          "complete a combination, and P27 took four times as long.")
        '(combination°)))

  ((test/P27 _)
   (let1 (people '(aldo beat carla david evi flip gary hugo ida))
     (⊦= 1260 (count* (q) (fresh° (g1 g2 g3) (group3° people g1 g2 g3) (=° q (list g1 g2 g3)))))
     (let1 (gs (run* (gs) (group° people '(2 2 5) gs)))
       (⊦= 756 (length gs))
       (⊦≠ #f (member '((aldo beat) (carla david) (evi flip gary hugo ida)) gs))))
   (p99 "P27 (**)"
        '("Group the elements of a set into disjoint subsets." (br)
          "a) In how many ways can a group of 9 people work in 3 disjoint subgroups of 2, 3 and 4 persons? Write a "
          "predicate that generates all the possibilities via backtracking."
          (code/pre "?- group3([aldo,beat,carla,david,evi,flip,gary,hugo,ida],G1,G2,G3).\nG1 = [aldo,beat], G2 = [carla,david,evi], G3 = [flip,gary,hugo,ida]\n...")
          "b) Generalize the above predicate in a way that we can specify a list of group sizes and the predicate will return a list of groups."
          (code/pre "?- group([aldo,beat,carla,david,evi,flip,gary,hugo,ida],[2,2,5],Gs).\nGs = [[aldo,beat],[carla,david],[evi,flip,gary,hugo,ida]]\n...")
          "Note that we do not want permutations of the group members; i.e. [[aldo,beat],...] is the same solution as "
          "[[beat,aldo],...]. However, we make a difference between [[aldo,beat],[carla,david],...] and [[carla,david],[aldo,beat],...]. "
          "You may find more about this combinatorial problem in a good book on discrete mathematics under the term \"multinomial coefficients\".")
        '("The counts are the multinomial coefficients 9!/(2!3!4!) = 1260 and 9!/(2!2!5!) = 756.")
        '("A combination that also answers the elements left out (" (code/inline "selectN/4") " of the classic "
          "solution) chooses each group from what the previous ones left.")
        '(group° group3° combination/rest°)))

  ((test/P28 _)
   (let1 (in '((a b c) (d e) (f g h) (d e) (i j k l) (m n) (o)))
     (⊦= '(((o) (d e) (d e) (m n) (a b c) (f g h) (i j k l))) (run* (s) (lsort° in s)))
     (⊦= '(((i j k l) (o) (a b c) (f g h) (d e) (d e) (m n))) (run* (s) (lfsort° in s))))
   (p99 "P28 (**)"
        '("Sorting a list of lists according to length of sublists" (br)
          "a) We suppose that a list (InList) contains elements that are lists themselves. The objective is to sort the "
          "elements of InList according to their length. E.g. short lists first, longer lists later, or vice versa."
          (code/pre "?- lsort([[a,b,c],[d,e],[f,g,h],[d,e],[i,j,k,l],[m,n],[o]],L).\nL = [[o], [d, e], [d, e], [m, n], [a, b, c], [f, g, h], [i, j, k, l]]")
          "b) Again, we suppose that a list (InList) contains elements that are lists themselves. But this time the "
          "objective is to sort the elements of InList according to their length frequency; i.e. in the default, where "
          "sorting is done ascendingly, lists with rare lengths are placed first, others with a more frequent length come later."
          (code/pre "?- lfsort([[a,b,c],[d,e],[f,g,h],[d,e],[i,j,k,l],[m,n],[o]],L).\nL = [[i, j, k, l], [o], [a, b, c], [f, g, h], [d, e], [d, e], [m, n]]"))
        '("Both answers are the page's, which relies on the stability of " (code/inline "keysort/2") ": lists of the same "
          "key keep their order.")
        '("Decorate, sort, undecorate. The decoration is a relation applied with " (code/inline "maplist°")
          " both ways, and the frequency of a length is the size of a " (code/inline "findall°") ".")
        '(lsort° keyed-by-length° lfsort° keyed-by-frequency°)))

  ((test/P31 _)
   (⊦= '(α) (run* (q) (is-prime° 7)))
   (⊦= '() (run* (q) (is-prime° 91)))
   (⊦= '(2 3 5 7 11 13 17 19 23 29) (filter (λ (n) (pair? (run* (q) (is-prime° n)))) (iota 30)))
   (⊦= (map build-num '(2 3 5 7)) (run 4 (p) (prime° p)))
   (p99 "P31 (**)"
        '("Determine whether a given integer number is prime." (code/pre "?- is_prime(7).\nYes"))
        '("A success is the answer " (code/inline "α") " (yes), a failure the empty list (no). The arithmetic of "
          (code/inline "(aux kanren arith)") " has a relational " (code/inline "prime°") " on binary numerals, which "
          "also enumerates the primes: the last check asks for the first four.")
        '((code/inline "\\+ has_factor(N,2)") " is " (code/inline "(not° (has-factor° p 2))") "; the candidate "
          "factors are 2 and the odd numbers up to the square root.")
        '(is-prime° has-factor°)))

  ((test/P32 _)
   (⊦= '(9) (run* (g) (gcd° 36 63 g)))
   (⊦= '(9) (run* (g) (is° g () (p99-gcd 36 63))))
   (p99 "P32 (**)"
        '("Determine the greatest common divisor of two positive integer numbers." (br) "Use Euclid's algorithm."
          (code/pre "?- gcd(36, 63, G).\nG = 9")
          "Define gcd as an arithmetic function; so you can use it like this:" (code/pre "?- G is gcd(36,63).\nG = 9"))
        '("Prolog extends " (code/inline "is/2") " with " (code/inline "arithmetic_function/1") "; here the relation, "
          "run to its single answer, is a Scheme procedure " (code/inline "p99-gcd") " that " (code/inline "is°") " can call.")
        '("Euclid's two clauses, the remainder computed by " (code/inline "is°") ".")
        '(gcd°)))

  ((test/P33 _)
   (⊦= '(α) (run* (q) (coprime° 35 64)))
   (⊦= '() (run* (q) (coprime° 35 63)))
   (p99 "P33 (*)"
        '("Determine whether two positive integer numbers are coprime." (br)
          "Two numbers are coprime if their greatest common divisor equals 1." (code/pre "?- coprime(35, 64).\nYes"))
        '("35 and 63 share the factor 7.")
        '("The definition is the statement: the gcd of P32 unifies with 1.")
        '(coprime°)))

  ((test/P34 _)
   (⊦= '(4) (run* (phi) (totient-phi° 10 phi)))
   (⊦= '(1) (run* (phi) (totient-phi° 1 phi)))
   (⊦= '(12 16 18) (map (λ (p) (car (run* (phi) (totient-phi° p phi)))) '(13 17 19)))
   (p99 "P34 (**)"
        '("Calculate Euler's totient function phi(m)." (br)
          "Euler's so-called totient function phi(m) is defined as the number of positive integers r (1 <= r < m) that "
          "are coprime to m." (br) "Example: m = 10: r = 1,3,7,9; thus phi(m) = 4. Note the special case: phi(1) = 1."
          (code/pre "?- Phi is totient_phi(10).\nPhi = 4")
          "Find out what the value of phi(m) is if m is a prime number. Euler's totient function plays an important role "
          "in one of the most widely used public key cryptography methods (RSA). In this exercise you should use the most "
          "primitive method to calculate this function (there are smarter ways that we shall discuss later).")
        '("For a prime p every smaller positive number is coprime to it, so phi(p) = p - 1, as the third check shows.")
        '("The most primitive method, with the accumulator of the classic solution: r goes from 1 to m-1 and the "
          "count grows when r and m are coprime. Collecting the same r with " (code/inline "findall°") " over "
          (code/inline "between°") " gives the same answer about ten times slower: the generator starts every test "
          "at once and the fair interleaving runs them side by side, each relation call paying for the others.")
        '(totient-phi° t-phi°)))

  ((test/P35 _)
   (⊦= '((3 3 5 7)) (run* (l) (prime-factors° 315 l)))
   (⊦= '((2 2 2 2 2 2 2 2 2 2)) (run* (l) (prime-factors° 1024 l)))
   (p99 "P35 (**)"
        '("Determine the prime factors of a given positive integer." (br)
          "Construct a flat list containing the prime factors in ascending order." (code/pre "?- prime_factors(315, L).\nL = [3,3,5,7]"))
        '("The candidate factors are 2 and then the odd numbers; the search stops at the square root of what is left, "
          "which is then a prime itself.")
        '("Four exclusive clauses, each guarded by a " (code/inline "test°") ", in place of a chain of cuts.")
        '(prime-factors° factors°)))

  ((test/P36 _)
   (⊦= '(((3 2) (5 1) (7 1))) (run* (l) (prime-factors-mult° 315 l)))
   (p99 "P36 (**)"
        '("Determine the prime factors of a given positive integer (2)." (br)
          "Construct a list containing the prime factors and their multiplicity." (code/pre "?- prime_factors_mult(315, L).\nL = [[3,2],[5,1],[7,1]]")
          "Hint: The problem is similar to problem P13.")
        '("Following the hint literally: the factors of P35 are run-length encoded by P10, then each pair is swapped.")
        '("A " (code/inline "maplist°") " with an anonymous relation swaps " (code/inline "[N,X]") " into "
          (code/inline "[X,N]") ".")
        '(prime-factors-mult°)))

  ((test/P37 _)
   (⊦= '(4) (run* (phi) (totient-improved° 10 phi)))
   (⊦= (map (λ (m) (car (run* (phi) (totient-phi° m phi)))) (iota 30 1))
       (map (λ (m) (car (run* (phi) (totient-improved° m phi)))) (iota 30 1)))
   (p99 "P37 (**)"
        '("Calculate Euler's totient function phi(m) (improved)." (br)
          "See problem P34 for the definition of Euler's totient function. If the list of the prime factors of a number m "
          "is known in the form of problem P36 then the function phi(m) can be efficiently calculated as follows: Let "
          "[[p1,m1],[p2,m2],[p3,m3],...] be the list of prime factors (and their multiplicities) of a given number m. "
          "Then phi(m) can be calculated with the following formula:"
          (code/pre "phi(m) = (p1 - 1) * p1**(m1 - 1) * (p2 - 1) * p2**(m2 - 1) * (p3 - 1) * p3**(m3 - 1) * ...")
          "Note that a**b stands for the b'th power of a.")
        '("Both methods agree on 1..30.")
        '("The product is accumulated along the factor list.")
        '(totient-improved° phi-product°)))

  ((test/P38 _)
   (let* ((count (λ (r) (set! p99-inferences 0) (let1 (phi (car (run* (phi) (r 10090 phi)))) (list phi p99-inferences))))
          (primitive (count totient-phi°))
          (improved (count totient-improved°)))
     (⊦= 4032 (car primitive))
     (⊦= 4032 (car improved))
     (⊨ (< (* 100 (cadr improved)) (cadr primitive)))
     (p99 "P38 (*)"
          '("Compare the two methods of calculating Euler's totient function." (br)
            "Use the solutions of problems P34 and P37 to compare the algorithms. Take the number of logical inferences "
            "as a measure for efficiency. Try to calculate phi(10090) as an example.")
          `("phi(10090) = 4032 both ways, since 10090 = 2 * 5 * 1009. This run counted " ,(number->string (cadr primitive))
            " relation calls for P34 and " ,(number->string (cadr improved)) " for P37; the test asks for a factor of "
            "100 at least.")
          '("A logical inference is a call of a relation: every relation of this suite counts its calls, the "
            (code/inline "tick°") " that " (code/inline "define-relation/p99") " puts in front of its body.")
          '())))

  ((test/P39 _)
   (⊦= '((11 13 17 19 23 29 31 37 41 43 47)) (run* (ps) (prime-list° 10 50 ps)))
   (⊦= '(()) (run* (ps) (prime-list° 24 28 ps)))
   (p99 "P39 (*)"
        '("A list of prime numbers." (br)
          "Given a range of integers by its lower and upper limit, construct a list of all prime numbers in that range.")
        '("A range without primes gives the empty list, which is why " (code/inline "findall°") " and not "
          (code/inline "bagof°") ".")
        '("Generate with " (code/inline "between°") ", test with P31, collect with " (code/inline "findall°") ".")
        '(prime-list°)))

  ((test/P40 _)
   (⊦= '((5 23)) (run* (l) (goldbach° 28 l)))
   (⊦= '((3 97)) (run* (l) (goldbach° 100 l)))
   (⊦= '() (run* (l) (goldbach° 27 l)))
   (p99 "P40 (**)"
        '("Goldbach's conjecture." (br)
          "Goldbach's conjecture says that every positive even number greater than 2 is the sum of two prime numbers. "
          "Example: 28 = 5 + 23. It is one of the most famous facts in number theory that has not been proved to be "
          "correct in the general case. It has been numerically confirmed up to very large numbers (much larger than we "
          "can go with our Prolog system). Write a predicate to find the two prime numbers that sum up to a given even integer."
          (code/pre "?- goldbach(28, L).\nL = [5,23]"))
        '("The answer is the decomposition with the smallest prime, the one that depth-first search finds first.")
        '("Fair interleaving would answer whichever candidate succeeds first, not the smallest one, so the order is "
          "made explicit with " (code/inline "if°") ", a soft cut that tries P+1 only when P fails.")
        '(goldbach° goldbach/from°)))

  ((test/P41 _)
   (⊦= '("10 = 3 + 7" "12 = 5 + 7" "14 = 3 + 11" "16 = 3 + 13" "18 = 5 + 13" "20 = 3 + 17")
       (goldbach-lines (car (run* (rows) (goldbach-list° 9 20 0 rows)))))
   (⊦= '("992 = 73 + 919" "1382 = 61 + 1321" "1856 = 67 + 1789" "1928 = 61 + 1867")
       (goldbach-lines (car (run* (rows) (goldbach-list° 1 2000 50 rows)))))
   (p99 "P41 (**)"
        '("A list of Goldbach compositions." (br)
          "Given a range of integers by its lower and upper limit, print a list of all even numbers and their Goldbach composition."
          (code/pre "?- goldbach_list(9,20).\n10 = 3 + 7\n12 = 5 + 7\n14 = 3 + 11\n16 = 3 + 13\n18 = 5 + 13\n20 = 3 + 17")
          "In most cases, if an even number is written as the sum of two prime numbers, one of them is very small. Very "
          "rarely, the primes are both bigger than say 50. Try to find out how many such cases there are in the range 2..3000."
          (code/pre "Example (for a print limit of 50):\n?- goldbach_list(1,2000,50).\n992 = 73 + 919\n1382 = 61 + 1321\n1856 = 67 + 1789\n1928 = 61 + 1867"))
        '("Both listings are the page's, line by line.")
        '("The relation answers the rows as data and " (code/inline "goldbach-lines") " prints them; the print limit "
          "is a filter on the smaller prime, and no limit is the limit 0. The numbers are visited one after the other, as "
          "the recursion of the classic solution does, so the rows come in order; a " (code/inline "findall°") " over "
          (code/inline "between°") " would collect them in the order of the interleaved stream.")
        '(goldbach-list° goldbach-row°)))

  ((test/P46 _)
   (⊦= '("true  true  true" "true  fail  true" "fail  true  fail" "fail  fail  fail")
       (table-lines (car (run* (rows) (table° '(A B) '(and A (or A B)) rows)))))
   (⊦= '(((A . true) (B . fail)) ((A . true) (B . true)))
       (as-set (run* (env) (assignment° '(A B) env) (eval° env '(and A (or A B)) 'true))))
   (p99 "P46 (**)"
        '("Truth tables for logical expressions." (br)
          "Define predicates and/2, or/2, nand/2, nor/2, xor/2, impl/2 and equ/2 (for logical equivalence) which succeed "
          "or fail according to the result of their respective operations; e.g. and(A,B) will succeed, if and only if both "
          "A and B succeed. Note that A and B can be Prolog goals (not only the constants true and fail). A logical "
          "expression in two variables can then be written in prefix notation, as in the following example: "
          "and(or(A,B),nand(A,B)). Now, write a predicate table/3 which prints the truth table of a given logical expression in two variables."
          (code/pre "?- table(A,B,and(A,or(A,B))).\ntrue  true  true\ntrue  fail  true\nfail  true  fail\nfail  fail  fail"))
        '("The table is the page's, line by line. Run backwards, the evaluator answers the assignments that make "
          "the expression true.")
        '("Prolog binds A and B to the goals " (code/inline "true") " and " (code/inline "fail") " and calls them; here an "
          "expression is data, its variables are symbols looked up in an environment, and " (code/inline "eval°")
          " relates it to its truth value. The connectives are relations over the two truth values.")
        '(table° eval° connective° negation° lookup° assignment° truth°)))

  ((test/P47 _)
   (⊦= '((and A (or A (not B)))) (run* (e) (infix° p99-levels '(A and (A or not B)) e)))
   (⊦= '("true  true  true" "true  fail  true" "fail  true  fail" "fail  fail  fail")
       (table-lines (car (run* (rows) (table/infix° '(A B) '(A and (A or not B)) rows)))))
   (⊦= '((or (and A B) C)) (run* (e) (infix° p99-levels '(A and B or C) e)))
   (⊦= '((and (and A B) C)) (run* (e) (infix° p99-levels '(A and B and C) e)))
   (p99 "P47 (*)"
        '("Truth tables for logical expressions (2)." (br)
          "Continue problem P46 by defining and/2, or/2, etc as being operators. This allows to write the logical "
          "expression in the more natural way, as in the example: A and (A or not B). Define operator precedence as "
          "usual; i.e. as in Java."
          (code/pre "?- table(A,B, A and (A or not B)).\ntrue  true  true\ntrue  fail  true\nfail  true  fail\nfail  fail  fail"))
        '("Scheme has no " (code/inline "op/3") ", so the infix expression is a list of tokens with parentheses as "
          "sublists, and parsing it is a relation: a grammar with one level per precedence. As in Java, not binds "
          "tighter than and, which binds tighter than xor, then or; impl and equ come last.")
        '("An operator of a level splits the tokens with " (code/inline "append°") "; the left part stays at the "
          "same level, which makes the operators associate to the left.")
        '(infix° unary° primary° table/infix°)))

  ((test/P48 _)
   (⊦= '("true  true  true  true" "true  true  fail  true" "true  fail  true  true" "true  fail  fail  true"
         "fail  true  true  true" "fail  true  fail  true" "fail  fail  true  true" "fail  fail  fail  true")
       (table-lines (car (run* (rows) (table/infix° '(A B C) '(A and (B or C) equ A and B or A and C) rows)))))
   (p99 "P48 (**)"
        '("Truth tables for logical expressions (3)." (br)
          "Generalize problem P47 in such a way that the logical expression may contain any number of logical variables. "
          "Define table/2 in a way that table(List,Expr) prints the truth table for the expression Expr, which contains "
          "the logical variables enumerated in List."
          (code/pre "?- table([A,B,C], A and (B or C) equ A and B or A and C).\ntrue  true  true  true\ntrue  true  fail  true\ntrue  fail  true  true\ntrue  fail  fail  true\nfail  true  true  true\nfail  true  fail  true\nfail  fail  true  true\nfail  fail  fail  true"))
        '("The distributive law is a tautology: the last column is all true.")
        '("Already general: " (code/inline "assignment°") " binds any list of variables.")
        '()))

  ((test/P49 _)
   (⊦= '(("0" "1")) (run* (c) (gray° 1 c)))
   (⊦= '(("00" "01" "11" "10")) (run* (c) (gray° 2 c)))
   (⊦= '(("000" "001" "011" "010" "110" "111" "101" "100")) (run* (c) (gray° 3 c)))
   (hash-table-clear! gray-cache)
   (set! p99-inferences 0)
   (run* (c) (gray/cached° 8 c))
   (let1 (first p99-inferences)
     (set! p99-inferences 0)
     (let1 (cached (run* (c) (gray/cached° 8 c)))
       (⊨ (< p99-inferences first))
       (⊦= (run* (c) (gray° 8 c)) cached)))
   (p99 "P49 (**)"
        '("Gray code." (br)
          "An n-bit Gray code is a sequence of n-bit strings constructed according to certain rules. For example,"
          (code/pre "n = 1: C(1) = ['0','1'].\nn = 2: C(2) = ['00','01','11','10'].\nn = 3: C(3) = ['000','001','011','010',´110´,´111´,´101´,´100´].")
          "Find out the construction rules and write a predicate with the following specification:"
          (code/pre "% gray(N,C) :- C is the N-bit Gray code")
          "Can you apply the method of \"result caching\" in order to make the predicate more efficient, when it is to be used repeatedly?")
        '("The reflected code: C(n) is C(n-1) prefixed by 0, then C(n-1) reversed and prefixed by 1. The cached "
          "relation answers a second query from its table, with fewer inferences than computing it again.")
        '((code/inline "asserta/1") " of a computed code becomes a hash table that the relation reads before computing.")
        '(gray° gray/cached°)))

  ((test/P50 _)
   (⊦= '(((hc a "0") (hc b "101") (hc c "100") (hc d "111") (hc e "1101") (hc f "1100")))
       (run* (hs) (huffman° '((fr a 45) (fr b 13) (fr c 12) (fr d 16) (fr e 9) (fr f 5)) hs)))
   (p99 "P50 (***)"
        '("Huffman code." (br)
          "First of all, consult a good book on discrete mathematics or algorithms for a detailed description of Huffman codes! "
          "We suppose a set of symbols with their frequencies, given as a list of fr(S,F) terms. Example: "
          "[fr(a,45),fr(b,13),fr(c,12),fr(d,16),fr(e,9),fr(f,5)]. Our objective is to construct a list hc(S,C) terms, "
          "where C is the Huffman code word for the symbol S. In our example, the result could be Hs = [hc(a,'0'), "
          "hc(b,'101'), hc(c,'100'), hc(d,'111'), hc(e,'1101'), hc(f,'1100')] [hc(a,'01'),...etc.]. The task shall be "
          "performed by the predicate huffman/2 defined as follows:"
          (code/pre "% huffman(Fs,Hs) :- Hs is the Huffman code table for the frequency table Fs"))
        '("The code is the one of the page: the two lightest trees are merged, the lighter one on the 0 side.")
        '("The queue is a list of " (code/inline "(F . Tree)") " pairs kept sorted with " (code/inline "keysort")
          "; the codes are read off the tree with an accumulated path.")
        '(huffman° huffman-tree° codes°)))

  ((test/P54 _)
   (⊦= '(α) (run* (q) (istree° '(t a (t b nil nil) nil))))
   (⊦= '() (run* (q) (istree° '(t a (t b nil nil)))))
   (⊦= '(α) (run* (q) (istree° p99-T1)))
   (⊦= '(nil (t α nil nil)) (run 2 (t) (istree° t)))
   (p99 "P54 (*)"
        '("Check whether a given term represents a binary tree" (br)
          "Write a predicate istree/1 which succeeds if and only if its argument is a Prolog term representing a binary tree."
          (code/pre "?- istree(t(a,t(b,nil,nil),nil)).\nYes\n?- istree(t(a,t(b,nil,nil))).\nNo"))
        '("A term " (code/inline "t(X,L,R)") " is the list " (code/inline "(t X L R)") "; the second term of the page "
          "has only two arguments and is not a tree. Run on a fresh term, the type check generates trees.")
        '("The two clauses of the inductive definition.")
        '(istree°)))

  ((test/P55 _)
   (let1 (ts (run* (t) (cbal-tree° 4 t)))
     (⊦= 4 (length ts))
     (⊦≠ #f (member '(t x (t x nil nil) (t x nil (t x nil nil))) ts))
     (⊦≠ #f (member '(t x (t x nil nil) (t x (t x nil nil) nil)) ts)))
   (⊦= '(1 1 2 1 4 4 4 1 8 16) (map (λ (n) (length (run* (t) (cbal-tree° n t)))) (iota 10)))
   (p99 "P55 (**)"
        '("Construct completely balanced binary trees" (br)
          "In a completely balanced binary tree, the following property holds for every node: The number of nodes in its "
          "left subtree and the number of nodes in its right subtree are almost equal, which means their difference is not "
          "greater than one. Write a predicate cbal_tree/2 to construct completely balanced binary trees for a given number "
          "of nodes. The predicate should generate all solutions via backtracking. Put the letter 'x' as information into all nodes of the tree."
          (code/pre "?- cbal_tree(4,T).\nT = t(x, t(x, nil, nil), t(x, nil, t(x, nil, nil))) ;\nT = t(x, t(x, nil, nil), t(x, t(x, nil, nil), nil)) ;\netc......No"))
        '("Four trees with 4 nodes, the two of the page among them; the second check counts them for 0 to 9 nodes.")
        '("The N-1 nodes below the root are halved; when the halves differ " (code/inline "distrib°") " tries both "
          "orders.")
        '(cbal-tree° distrib°)))

  ((test/P56 _)
   (⊦= '(α) (run* (q) (symmetric° '(t a (t b nil (t c nil nil)) (t d (t e nil nil) nil)))))
   (⊦= '() (run* (q) (symmetric° p99-T1)))
   (p99 "P56 (**)"
        '("Symmetric binary trees" (br)
          "Let us call a binary tree symmetric if you can draw a vertical line through the root node and then the right "
          "subtree is the mirror image of the left subtree. Write a predicate symmetric/1 to check whether a given binary "
          "tree is symmetric. Hint: Write a predicate mirror/2 first to check whether one tree is the mirror image of "
          "another. We are only interested in the structure, not in the contents of the nodes.")
        '("The contents of the nodes are ignored, so the first tree is symmetric although its labels are not.")
        '((code/inline "mirror°") " pairs the left subtree of one tree with the right subtree of the other.")
        '(mirror° symmetric°)))

  ((test/P57 _)
   (⊦= '((t 3 (t 2 (t 1 nil nil) nil) (t 5 nil (t 7 nil nil)))) (run* (t) (construct° '(3 2 5 7 1) t)))
   (⊦= '(α) (run* (q) (test-symmetric° '(5 3 18 1 4 12 21))))
   (⊦= '() (run* (q) (test-symmetric° '(3 2 5 7 4))))
   (p99 "P57 (**)"
        '("Binary search trees (dictionaries)" (br)
          "Use the predicate add/3, developed in chapter 4 of the course, to write a predicate to construct a binary search "
          "tree from a list of integer numbers."
          (code/pre "?- construct([3,2,5,7,1],T).\nT = t(3, t(2, t(1, nil, nil), nil), t(5, nil, t(7, nil, nil)))")
          "Then use this predicate to test the solution of the problem P56."
          (code/pre "?- test_symmetric([5,3,18,1,4,12,21]).\nYes\n?- test_symmetric([3,2,5,7,4]).\nNo"))
        '("Chapter 4 of the course is not on the page; " (code/inline "add°") " is the usual insertion, which leaves "
          "the tree as it is when the key is already there.")
        '("The insertions are folded over the list with an accumulator.")
        '(add° construct° construct/acc° test-symmetric°)))

  ((test/P58 _)
   (⊦= (as-set '((t x (t x nil (t x nil nil)) (t x (t x nil nil) nil)) (t x (t x (t x nil nil) nil) (t x nil (t x nil nil)))))
       (as-set (car (run* (ts) (sym-cbal-trees° 5 ts)))))
   (let ((generate-and-test (map (λ (n) (length (car (run* (ts) (sym-cbal-trees° n ts))))) (iota 12)))
         (smarter (map (λ (n) (length (run* (t) (sym-cbal-tree° n t)))) (iota 12))))
     (⊦= '(1 1 0 1 0 2 0 1 0 4 0 4) generate-and-test)
     (⊦= generate-and-test smarter))
   (⊦= 256 (count* (t) (sym-cbal-tree° 57 t)))
   (p99 "P58 (**)"
        '("Generate-and-test paradigm" (br)
          "Apply the generate-and-test paradigm to construct all symmetric, completely balanced binary trees with a given number of nodes."
          (code/pre "?- sym_cbal_trees(5,Ts).\nTs = [t(x, t(x, nil, t(x, nil, nil)), t(x, t(x, nil, nil), nil)), \nt(x, t(x, t(x, nil, nil), nil), t(x, nil, t(x, nil, nil)))]")
          "How many such trees are there with 57 nodes? Investigate about how many solutions there are for a given number "
          "of nodes? What if the number is even? Write an appropriate predicate.")
        '("There are 256 with 57 nodes. With an even number of nodes there are none but the empty tree, since the two "
          "subtrees cannot have the same size. Generate-and-test and the smarter generator agree from 0 to 11 nodes.")
        '("Generate-and-test is " (code/inline "findall°") " over P55 and P56. The appropriate predicate builds only the "
          "left subtree, a completely balanced tree of (N-1)/2 nodes, and mirrors it: the 256 trees with 57 nodes are "
          "the 256 trees with 28.")
        '(sym-cbal-trees° sym-cbal-tree°)))

  ((test/P59 _)
   (let1 (ts (run* (t) (hbal-tree° 3 t)))
     (⊦= 15 (length ts))
     (⊦≠ #f (member '(t x (t x (t x nil nil) (t x nil nil)) (t x (t x nil nil) (t x nil nil))) ts))
     (⊦≠ #f (member '(t x (t x (t x nil nil) (t x nil nil)) (t x (t x nil nil) nil)) ts)))
   (p99 "P59 (**)"
        '("Construct height-balanced binary trees" (br)
          "In a height-balanced binary tree, the following property holds for every node: The height of its left subtree "
          "and the height of its right subtree are almost equal, which means their difference is not greater than one. "
          "Write a predicate hbal_tree/2 to construct height-balanced binary trees for a given height. The predicate should "
          "generate all solutions via backtracking. Put the letter 'x' as information into all nodes of the tree."
          (code/pre "?- hbal_tree(3,T).\nT = t(x, t(x, t(x, nil, nil), t(x, nil, nil)), t(x, t(x, nil, nil), \nt(x, nil, nil))) ;\nT = t(x, t(x, t(x, nil, nil), t(x, nil, nil)), t(x, t(x, nil, nil),\nnil)) ;\netc......No"))
        '("15 trees of height 3, the two of the page among them.")
        '("The subtrees of a tree of height H have heights H-1 and H-1, H-1 and H-2, or H-2 and H-1.")
        '(hbal-tree° heights°)))

  ((test/P60 _)
   (⊦= '(0 1 2 4 7 12 20) (map (λ (h) (car (run* (n) (min-nodes° h n)))) (iota 7)))
   (⊦= '(5) (run* (h) (max-height° 15 h)))
   (⊦= '(4) (run* (h) (min-height° 15 h)))
   (⊦= 1553 (count* (t) (hbal-tree-nodes° 15 t)))
   (⊨ (every (λ (t) (equal? '(15) (run* (n) (bt-nodes° t n)))) (run 20 (t) (hbal-tree-nodes° 15 t))))
   (p99 "P60 (**)"
        '("Construct height-balanced binary trees with a given number of nodes" (br)
          "Consider a height-balanced binary tree of height H. What is the maximum number of nodes it can contain? Clearly, "
          "MaxN = 2**H - 1. However, what is the minimum number MinN? This question is more difficult. Try to find a "
          "recursive statement and turn it into a predicate minNodes/2 defined as follows:"
          (code/pre "% minNodes(H,N) :- N is the minimum number of nodes in a height-balanced binary tree of height H.\n(integer,integer), (+,?)")
          "On the other hand, we might ask: what is the maximum height H a height-balanced binary tree with N nodes can have?"
          (code/pre "% maxHeight(N,H) :- H is the maximum height of a height-balanced binary tree with N nodes\n(integer,integer), (+,?)")
          "Now, we can attack the main problem: construct all the height-balanced binary trees with a given number of nodes."
          (code/pre "% hbal_tree_nodes(N,T) :- T is a height-balanced binary tree with N nodes.")
          "Find out how many height-balanced trees exist for N = 15.")
        '("The recursive statement is MinN(H) = 1 + MinN(H-1) + MinN(H-2), with MinN(0) = 0 and MinN(1) = 1: a "
          "Fibonacci number minus one. 1553 trees have 15 nodes, with heights from 4 to 5.")
        '("Generating every tree of height 4 and 5 and counting their nodes would build more than a hundred thousand "
          "trees; " (code/inline "nodes-split°") " splits the nodes between the subtrees, within the bounds that their "
          "heights allow, before recursing.")
        '(min-nodes° min-nodes/acc° max-height° max-height/from° min-height° hbal-tree-nodes° hbal/nodes° nodes-split°)))

  ((test/P61 _)
   (⊦= '(3) (run* (n) (count-leaves° p99-T1 n)))
   (⊦= '(0) (run* (n) (count-leaves° 'nil n)))
   (p99 "P61 (*)"
        '("Count the leaves of a binary tree" (br)
          "A leaf is a node with no successors. Write a predicate count_leaves/2 to count them."
          (code/pre "% count_leaves(T,N) :- the binary tree T has N leaves"))
        '("The tree is T1 of the page, t(a,t(b,t(d,nil,nil),t(e,nil,nil)),t(c,nil,t(f,t(g,nil,nil),nil))).")
        '("A node that is not a leaf has a successor: " (code/inline "(≠° (list l r) '(nil nil))") " keeps the "
          "clauses exclusive.")
        '(count-leaves°)))

  ((test/P61A _)
   (⊦= '((d e g)) (run* (s) (leaves° p99-T1 s)))
   (p99 "P61A (*)"
        '("Collect the leaves of a binary tree in a list" (br)
          "A leaf is a node with no successors. Write a predicate leaves/2 to collect them in a list."
          (code/pre "% leaves(T,S) :- S is the list of all leaves of the binary tree T"))
        '("The leaves of T1, from left to right.")
        '("As P61, appending instead of adding.")
        '(leaves°)))

  ((test/P62 _)
   (⊦= '((a b c f)) (run* (s) (internals° p99-T1 s)))
   (p99 "P62 (*)"
        '("Collect the internal nodes of a binary tree in a list" (br)
          "An internal node of a binary tree has either one or two non-empty successors. Write a predicate internals/2 to collect them in a list."
          (code/pre "% internals(T,S) :- S is the list of internal nodes of the binary tree T."))
        '("The internal nodes of T1, in preorder.")
        '("The complement of P61A.")
        '(internals°)))

  ((test/P62B _)
   (⊦= '((b c)) (run* (s) (atlevel° p99-T1 2 s)))
   (⊦= '((d e f)) (run* (s) (atlevel° p99-T1 3 s)))
   (⊦= '((a b c d e f g)) (run* (s) (levelorder° p99-T1 s)))
   (p99 "P62B (*)"
        '("Collect the nodes at a given level in a list" (br)
          "A node of a binary tree is at level N if the path from the root to the node has length N-1. The root node is "
          "at level 1. Write a predicate atlevel/3 to collect all nodes at a given level in a list."
          (code/pre "% atlevel(T,L,S) :- S is the list of nodes of the binary tree T at level L")
          "Using atlevel/3 it is easy to construct a predicate levelorder/2 which creates the level-order sequence of the "
          "nodes. However, there are more efficient ways to do that.")
        '("The level-order sequence of T1 is its letters in order.")
        '((code/inline "levelorder°") " is the easy construction, one " (code/inline "atlevel°") " per level until a "
          "level is empty.")
        '(atlevel° levelorder° levelorder/from°)))

  ((test/P63 _)
   (⊦= '((t x (t x (t x nil nil) (t x nil nil)) (t x (t x nil nil) nil))) (run* (t) (complete-binary-tree° 6 t)))
   (⊦= '(α) (run* (q) (complete-binary-tree° 3 '(t x (t x nil nil) (t x nil nil)))))
   (⊦= '() (run* (q) (complete-binary-tree° 3 '(t x (t x (t x nil nil) nil) nil))))
   (for-each (λ (n)
               (let1 (t (car (run* (t) (complete-binary-tree° n t))))
                 (⊦= (list n) (run* (m) (bt-nodes° t m)))
                 (⊦= (list (integer-length n)) (run* (h) (height° t h)))
                 (⊨ (left-adjusted? t))))
             (iota 33))
   (p99 "P63 (**)"
        '("Construct a complete binary tree" (br)
          "A complete binary tree with height H is defined as follows: The levels 1,2,3,...,H-1 contain the maximum number "
          "of nodes (i.e 2**(i-1) at the level i, note that we start counting the levels from 1 at the root). In level H, "
          "which may contain less than the maximum possible number of nodes, all the nodes are \"left-adjusted\". This "
          "means that in a levelorder tree traversal all internal nodes come first, the leaves come second, and empty "
          "successors (the nil's which are not really nodes!) come last. Particularly, complete binary trees are used as "
          "data structures (or addressing schemes) for heaps. We can assign an address number to each node in a complete "
          "binary tree by enumerating the nodes in levelorder, starting at the root with number 1. In doing so, we realize "
          "that for every node X with address A the following property holds: The address of X's left and right "
          "successors are 2*A and 2*A+1, respectively, supposed the successors do exist. This fact can be used to "
          "elegantly construct a complete binary tree structure. Write a predicate complete_binary_tree/2 with the following specification:"
          (code/pre "% complete_binary_tree(N,T) :- T is a complete binary tree with N nodes. (+,?)")
          "Test your predicate in an appropriate way.")
        '("The appropriate test: for 0 to 32 nodes the tree has N nodes, height floor(log2 N) + 1, and in level order "
          "no node follows an empty successor. With the tree given, the relation checks it.")
        '("The node at address A exists when A <= N; the flow (+,?) works since the address is the only computed term.")
        '(complete-binary-tree° cbt/address° bt-nodes°)))

  ((test/P64 _)
   (⊦= '((t n 8 1 (t k 6 2 (t c 2 3 (t a 1 4 nil nil) (t h 5 4 (t g 4 5 (t e 3 6 nil nil) nil) nil)) (t m 7 3 nil nil))
            (t u 12 2 (t p 9 3 nil (t s 11 4 (t q 10 5 nil nil) nil)) nil)))
       (run* (pt) (layout-binary-tree° p99-tree64 pt)))
   (p99 "P64 (**)"
        '("Layout a binary tree (1)" (br)
          "Given a binary tree as the usual Prolog term t(X,L,R) (or nil). As a preparation for drawing the tree, a layout "
          "algorithm is required to determine the position of each node in a rectangular grid. Several layout methods are "
          "conceivable, one of them is shown in the illustration below. In this layout strategy, the position of a node v "
          "is obtained by the following two rules: x(v) is equal to the position of the node v in the inorder sequence; "
          "y(v) is equal to the depth of the node v in the tree. In order to store the position of the nodes, we extend the "
          "Prolog term representing a node (and its successors) as follows:"
          (code/pre "% nil represents the empty tree (as usual)\n% t(W,X,Y,L,R) represents a (non-empty) binary tree with root W \"positioned\" at (X,Y), and subtrees L and R")
          "Write a predicate layout_binary_tree/2 with the following specification:"
          (code/pre "% layout_binary_tree(T,PT) :- PT is the \"positioned\" binary tree obtained from the binary tree T. (+,?)")
          "Test your predicate in an appropriate way.")
        '("The tree is the one of the illustration, n(k(c(a,h(g(e,·),·)),m),u(p(·,s(q,·)),·)); its inorder sequence "
          "is a c e g h k m n p q s u, which numbers the columns.")
        '("The next free column is threaded through the inorder traversal, in and out, as a pair of accumulators.")
        '(layout-binary-tree° layout1°)))

  ((test/P65 _)
   (⊦= '((t n 15 1 (t k 7 2 (t c 3 3 (t a 1 4 nil nil) (t e 5 4 (t d 4 5 nil nil) (t g 6 5 nil nil))) (t m 11 3 nil nil))
            (t u 23 2 (t p 19 3 nil (t q 21 4 nil nil)) nil)))
       (run* (pt) (layout-binary-tree2° p99-tree65 pt)))
   (p99 "P65 (**)"
        '("Layout a binary tree (2)" (br)
          "An alternative layout method is depicted in the illustration opposite. Find out the rules and write the "
          "corresponding Prolog predicate. Hint: On a given level, the horizontal distance between neighboring nodes is "
          "constant. Use the same conventions as in problem P64 and test your predicate in an appropriate way.")
        '("The tree of the illustration is n(k(c(a,e(d,g)),m),u(p(·,q),·)), of height 5. The rule: the successors "
          "of a node at level Y are 2**(H-Y-1) columns to its left and right, and the leftmost node is on column 1.")
        '("The height and the depth of the leftmost branch fix the column of the root; then the distance halves at "
          "each level down.")
        '(layout-binary-tree2° layout2° height° left-depth°)))

  ((test/P66 _)
   (⊦= '((t n 5 1 (t k 3 2 (t c 2 3 (t a 1 4 nil nil) (t e 3 4 (t d 2 5 nil nil) (t g 4 5 nil nil))) (t m 4 3 nil nil))
            (t u 7 2 (t p 6 3 nil (t q 7 4 nil nil)) nil)))
       (run* (pt) (layout-binary-tree3° p99-tree65 pt)))
   (⊦= '((t a 1 1 nil nil)) (run* (pt) (layout-binary-tree3° '(t a nil nil) pt)))
   (p99 "P66 (***)"
        '("Layout a binary tree (3)" (br)
          "Yet another layout strategy is shown in the illustration opposite. The method yields a very compact layout "
          "while maintaining a certain symmetry in every node. Find out the rules and write the corresponding Prolog "
          "predicate. Hint: Consider the horizontal distance between a node and its successor nodes. How tight can you "
          "pack together two subtrees to construct the combined binary tree? Use the same conventions as in problem P64 "
          "and P65 and test your predicate in an appropriate way. Note: This is a difficult problem. Don't give up too "
          "early! Which layout do you like most?")
        '("The rule: both successors of a node are the same number of columns away from it, the least number, at "
          "least 1, that keeps the two subtrees a column apart on every level. This one, the most compact, is the "
          "layout we like most.")
        '("A first pass computes, bottom up, the distance of each node and the left and right contours of its "
          "subtree; a second pass places the nodes from the root, whose column makes the leftmost node land on 1.")
        '(layout-binary-tree3° spread° place°)))

  ((test/P67 _)
   (⊦= '("a(b(d,e),c(,f(g,)))") (map unchars (run* (s) (tree-string° p99-T1 s))))
   (⊦= (list p99-T1) (run* (t) (tree-string° t (chars "a(b(d,e),c(,f(g,)))"))))
   (⊦= '((t a nil nil)) (run* (t) (tree-string° t (chars "a"))))
   (⊦= '() (run* (t) (tree-string° t (chars "a(b,c"))))
   (p99 "P67 (**)"
        '("A string representation of binary trees" (br)
          "Somebody represents binary trees as strings of the following type (see example opposite): a(b(d,e),c(,f(g,)))"
          (br) "a) Write a Prolog predicate which generates this string representation, if the tree is given as usual (as "
          "nil or t(X,L,R) term). Then write a predicate which does this inverse; i.e. given the string representation, "
          "construct the tree in the usual form. Finally, combine the two predicates in a single predicate tree_string/2 "
          "which can be used in both directions." (br)
          "b) Write the same predicate tree_string/2 using difference lists and a single predicate tree_dlist/2 which "
          "does the conversion between a tree and a difference list in both directions." (br)
          "For simplicity, suppose the information in the nodes is a single letter and there are no spaces in the string.")
        '("One relation answers both parts: written over a difference list, it is the grammar of the strings, and the "
          "same goals print a tree and parse a string.")
        '("A string is a list of one-character symbols (" (code/inline "chars") " and " (code/inline "unchars")
          " convert); each clause consumes the node before recursing, which makes the parse terminate.")
        '(tree-string° tree-dl° node-letter°)))

  ((test/P68 _)
   (⊦= '("abdecfg") (map unchars (run* (s) (preorder-dl° p99-T1 s '()))))
   (⊦= '("dbeacgf") (map unchars (run* (s) (inorder-dl° p99-T1 s '()))))
   (⊦= 5 (length (run* (t) (preorder-dl° t (chars "abc") '()))))
   (⊦= (list p99-T1) (run* (t) (pre-in-tree° (chars "abdecfg") (chars "dbeacgf") t)))
   (⊦= (as-set '((t a (t b nil nil) (t a nil nil)) (t a (t b nil (t a nil nil)) nil)))
       (as-set (run* (t) (pre-in-tree° (chars "aba") (chars "baa") t))))
   (p99 "P68 (**)"
        '("Preorder and inorder sequences of binary trees" (br)
          "We consider binary trees with nodes that are identified by single lower-case letters, as in the example of problem P67." (br)
          "a) Write predicates preorder/2 and inorder/2 that construct the preorder and inorder sequence of a given binary "
          "tree, respectively. The results should be atoms, e.g. 'abdecfg' for the preorder sequence of the example in problem P67." (br)
          "b) Can you use preorder/2 from problem part a) in the reverse direction; i.e. given a preorder sequence, "
          "construct a corresponding tree? If not, make the necessary arrangements." (br)
          "c) If both the preorder sequence and the inorder sequence of the nodes of a binary tree are given, then the "
          "tree is determined unambiguously. Write a predicate pre_in_tree/3 that does the job." (br)
          "d) Solve problems a) to c) using difference lists. Cool! Use the predefined predicate time/1 to compare the solutions." (br)
          "What happens if the same character appears in more than one node. Try for instance pre_in_tree(aba,baa,T).")
        '("b) Yes: on a difference list the preorder consumes a node before its subtrees, so run backwards it "
          "enumerates the trees with that sequence, 5 for abc. c) The preorder generates and the inorder checks. With "
          "repeated letters the tree is no longer determined: pre_in_tree(aba,baa,T) has two answers.")
        '("Only the difference-list version (d) is written: it answers a) to c). The inorder recurses on the left "
          "subtree before consuming, so it serves as the check and not as the generator.")
        '(preorder-dl° inorder-dl° pre-in-tree°)))

  ((test/P69 _)
   (⊦= '("abd..e..c.fg...") (map unchars (run* (s) (tree-dotstring° p99-T1 s))))
   (⊦= (list p99-T1) (run* (t) (tree-dotstring° t (chars "abd..e..c.fg..."))))
   (⊦= '() (run* (t) (tree-dotstring° t (chars "ab.."))))
   (p99 "P69 (**)"
        '("Dotstring representation of binary trees" (br)
          "We consider again binary trees with nodes that are identified by single lower-case letters, as in the example "
          "of problem P67. Such a tree can be represented by the preorder sequence of its nodes in which dots (.) are "
          "inserted where an empty subtree (nil) is encountered during the tree traversal. For example, the tree shown in "
          "problem P67 is represented as 'abd..e..c.fg...'. First, try to establish a syntax (BNF or syntax diagrams) and "
          "then write a predicate tree_dotstring/2 which does the conversion in both directions. Use difference lists.")
        '("The syntax: <tree> ::= '.' | <letter> <tree> <tree>. A string with a missing subtree is refused.")
        '("Each production of the grammar is a clause over the difference list.")
        '(tree-dotstring° dotstring-dl°)))

  ((test/P70B _)
   (⊦= '(α) (run* (q) (mtree° p99-mtree)))
   (⊦= '() (run* (q) (mtree° '(t a (t b ())))))
   (p99 "P70B (*)"
        '("Check whether a given term represents a multiway tree" (br)
          "Write a predicate istree/1 which succeeds if and only if its argument is a Prolog term representing a multiway tree."
          (code/pre "?- istree(t(a,[t(f,[t(g,[])]),t(c,[]),t(b,[t(d,[]),t(e,[])])])).\nYes"))
        '("A multiway tree is " (code/inline "(t X F)") " with F a list of trees, the forest.")
        '("Two mutually recursive relations, for a tree and for a forest.")
        '(mtree° forest°)))

  ((test/P70C _)
   (⊦= '(2) (run* (n) (nnodes° '(t a ((t f ()))) n)))
   (⊦= '(7) (run* (n) (nnodes° p99-mtree n)))
   (⊦= (as-set '((t α ((t β ((t γ ()))))) (t α ((t β ()) (t γ ()))))) (as-set (run* (t) (nnodes/gen° t 3))))
   (⊦= '(1 1 2 5 14 42) (map (λ (n) (length (run* (t) (nnodes/gen° t n)))) (iota 6 1)))
   (p99 "P70C (*)"
        '("Count the nodes of a multiway tree" (br)
          "Write a predicate nnodes/1 which counts the nodes of a given multiway tree."
          (code/pre "?- nnodes(t(a,[t(f,[])]),N).\nN = 2")
          "Write another version of the predicate that allows for a flow pattern (o,i).")
        '("With the flow (o,i) the relation generates the shapes of the trees with N nodes, the labels left as fresh "
          "variables: the Catalan numbers 1, 1, 2, 5, 14, 42.")
        '("The page writes nnodes/1 for a predicate of two arguments. The (o,i) version splits the nodes among the "
          "successors with " (code/inline "between°") " before recursing.")
        '(nnodes° nnodes/forest° nnodes/gen° forest/gen°)))

  ((test/P70 _)
   (⊦= (list p99-mtree) (run* (t) (mtree-string° t (chars "afg^^c^bd^e^^^"))))
   (⊦= '("afg^^c^bd^e^^^") (map unchars (run* (s) (mtree-string° p99-mtree s))))
   (p99 "P70 (**)"
        '("Tree construction from a node string" (br)
          "We suppose that the nodes of a multiway tree contain single characters. In the depth-first order sequence of "
          "its nodes, a special character ^ has been inserted whenever, during the tree traversal, the move is a backtrack "
          "to the previous level. By this rule, the tree in the figure opposite is represented as: afg^^c^bd^e^^^ "
          "Define the syntax of the string and write a predicate tree(String,Tree) to construct the Tree when the String "
          "is given. Work with atoms (instead of strings). Make your predicate work in both directions.")
        '("The syntax: <tree> ::= <letter> <forest> '^' and <forest> ::= <empty> | <tree> <forest>.")
        '("The grammar over a difference list, both directions.")
        '(mtree-string° mtree-dl° mforest-dl°)))

  ((test/P71 _)
   (⊦= '(9) (run* (n) (ipl° p99-mtree n)))
   (p99 "P71 (*)"
        '("Determine the internal path length of a tree" (br)
          "We define the internal path length of a multiway tree as the total sum of the path lengths from the root to "
          "all nodes of the tree. By this definition, the tree in the figure of problem P70 has an internal path length "
          "of 9. Write a predicate ipl(Tree,IPL) for the flow pattern (+,-).")
        '("0 for a, 1 for f, c and b, 2 for g, d and e.")
        '("The depth is passed down, the sums come up.")
        '(ipl° ipl/depth° ipl/forest°)))

  ((test/P72 _)
   (⊦= '((g f c d e b a)) (run* (s) (bottom-up° p99-mtree s)))
   (⊦= (as-set '((t a ((t b ((t c ()))))) (t a ((t c ()) (t b ())))))
       (as-set (run 2 (t) (bottom-up° t '(c b a)))))
   (p99 "P72 (*)"
        '("Construct the bottom-up order sequence of the tree nodes" (br)
          "Write a predicate bottom_up(Tree,Seq) which constructs the bottom-up sequence of the nodes of the multiway tree "
          "Tree. Seq should be a Prolog list. What happens if you run your predicate backwords?")
        '("Backwards, the sequence c b a has two trees, which the relation finds; then it keeps looking forever, "
          "since a node is consumed only after its successors and a forest can always be tried one level deeper, so "
          "the check asks for the first two.")
        '("A node comes after its forest in the difference list.")
        '(bottom-up° bottom-up-dl° bu-forest-dl°)))

  ((test/P73 _)
   (⊦= '((|(| a b c |)|)) (run* (l) (tree-ltl° '(t a ((t b ()) (t c ()))) l)))
   (⊦= '((|(| a |(| b c |)| |)|)) (run* (l) (tree-ltl° '(t a ((t b ((t c ()))))) l)))
   (⊦= '((t a ((t b ((t c ())))))) (run* (t) (tree-ltl° t '(|(| a |(| b c |)| |)|))))
   (⊦= (list p99-mtree) (run* (t) (tree-ltl° t '(|(| a |(| f g |)| c |(| b d e |)| |)|))))
   (p99 "P73 (**)"
        '("Lisp-like tree representation" (br)
          "There is a particular notation for multiway trees in Lisp. [...] Note that in the \"lispy\" notation a node "
          "with successors (children) in the tree is always the first element in a list, followed by its children. The "
          "\"lispy\" representation of a multiway tree is a sequence of atoms and parentheses '(' and ')', which we shall "
          "collectively call \"tokens\". We can represent this sequence of tokens as a Prolog list; e.g. the lispy "
          "expression (a (b c)) could be represented as the Prolog list ['(', a, '(', b, c, ')', ')']. Write a predicate "
          "tree_ltl(T,LTL) which constructs the \"lispy token list\" LTL if the tree is given as term T in the usual Prolog notation."
          (code/pre "?- tree_ltl(t(a,[t(b,[]),t(c,[])]),LTL).\nLTL = ['(', a, '(', b, c, ')', ')']")
          "As a second, even more interesting exercise try to rewrite tree_ltl/2 in a way that the inverse conversion is "
          "also possible: Given the list LTL, construct the Prolog tree T. Use difference lists.")
        '("The page's example does not match its own rule: the tokens it shows are those of (a (b c)), the tree "
          "t(a,[t(b,[t(c,[])])]); the tree t(a,[t(b,[]),t(c,[])]) is (a b c). The test checks both.")
        '("The parentheses are the symbols " (code/inline "|(|") " and " (code/inline "|)|") "; the relation is a "
          "grammar over the difference list and runs in both directions.")
        '(tree-ltl° ltl-dl° ltl-forest-dl°)))

  ((test/P80 _)
   (let ((hf '((b - c) (f - c) (g - h) d (f - b) (k - f) (h - g)))
         (adj '((n b (c f)) (n c (b f)) (n d ()) (n f (b c k)) (n g (h)) (n h (g)) (n k (f)))))
     (⊦= (list p99-graph) (run* (g) (hf->term° 'graph hf g)))
     (⊦= (list adj) (run* (a) (term->adj° p99-graph a)))
     (⊦= (list p99-graph) (run* (g) (adj->term° 'graph adj g)))
     (⊦= '(((b - c) (b - f) (c - f) (f - k) (g - h) d)) (run* (hf) (term->hf° p99-graph hf)))
     (⊦= (list p99-graph) (run* (g) (fresh° (hf) (term->hf° p99-graph hf) (hf->term° 'graph hf g)))))
   (let ((digraph '(digraph (r s t u v) ((a s r) (a s u) (a u r) (a u s) (a v u)))))
     (⊦= (list digraph) (run* (g) (hf->term° 'digraph '((s > r) t (u > r) (s > u) (u > s) (v > u)) g)))
     (⊦= '(((n r ()) (n s (r u)) (n t ()) (n u (r s)) (n v (u)))) (run* (a) (term->adj° digraph a))))
   (let ((labelled '(digraph (k m p q) ((a m q 7) (a p m 5) (a p q 9))))
         (adj '((n k ()) (n m ((q / 7))) (n p ((m / 5) (q / 9))) (n q ()))))
     (⊦= (list labelled) (run* (g) (hf->term° 'digraph '((p > q / 9) (m > q / 7) k (p > m / 5)) g)))
     (⊦= (list adj) (run* (a) (term->adj° labelled a)))
     (⊦= (list labelled) (run* (g) (adj->term° 'digraph adj g)))
     (⊦= '(((m > q / 7) (p > m / 5) (p > q / 9) k)) (run* (hf) (term->hf° labelled hf))))
   (p99 "P80 (***)"
        '("Conversions" (br)
          "Write predicates to convert between the different graph representations. With these predicates, all "
          "representations are equivalent; i.e. for the following problems you can always pick freely the most convenient "
          "form. The reason this problem is rated (***) is not because it's particularly difficult, but because it's a lot "
          "of work to deal with all the special cases." (br)
          "[The page introduces the edge-clause, graph-term, adjacency-list and human-friendly forms with the graph "
          "graph([b,c,d,f,g,h,k],[e(b,c),e(b,f),e(c,f),e(f,k),e(g,h)]) = [b-c, f-c, g-h, d, f-b, k-f, h-g], the digraph "
          "digraph([r,s,t,u,v],[a(s,r),a(s,u),a(u,r),a(u,s),a(v,u)]) = [s > r, t, u > r, s > u, u > s, v > u] and the "
          "labelled digraph [p>q/9, m>q/7, k, p>m/5].]")
        '("Two slips of the page show up: its adjacency list of the digraph gives n(u,[r]) where the arcs a(u,r) and "
          "a(u,s) make it n(u,[r,s]), and its graph-term of the labelled digraph has a(m,p,7) where the other three forms "
          "say a(m,q,7). The conversions answer the consistent forms. The edge-clause form is a relation itself, as "
          (code/inline "empsalary°") " is in the other microKanren suites.")
        '("The graph-term form is the hub. The sets are " (code/inline "findall°") " sorted with the standard order "
          "of terms (" (code/inline "set-of°") ", which unlike " (code/inline "setof/3") " also answers the empty set); "
          "a human-friendly item relates to its edge with the same relation in both directions, and an adjacency list "
          "is the neighbours of each node.")
        '(hf->term° hf-node° hf-edge° hf-item° ordered° term->hf° edge->hf-item° edge-of° term->adj° neighbours° adjacent°
          neighbour-entry° adj->term° adj-edge°)))

  ((test/P81 _)
   (⊦= '((b c f k) (b f k)) (as-set (run* (p) (path° p99-graph 'b 'k p))))
   (⊦= '() (run* (p) (path° p99-graph 'g 'b p)))
   (⊦= '((s r) (s u r)) (as-set (run* (p) (path° '(digraph (r s t u v) ((a s r) (a s u) (a u r) (a u s) (a v u))) 's 'r p))))
   (p99 "P81 (**)"
        '("Path from one node to another one" (br)
          "Write a predicate path(G,A,B,P) to find an acyclic path P from node A to node b in the graph G. The predicate "
          "should return all paths via backtracking.")
        '("Two paths from b to k in the graph of the page, none from g to b. On the digraph the arcs are followed in their "
          "direction only: s > r directly, or through u.")
        '("The path grows backwards from B until it reaches A; " (code/inline "\\+ memberchk(X,Visited)") " is "
          (code/inline "not-member°") ", a disequality with each visited node.")
        '(path° path/visited°)))

  ((test/P82 _)
   (⊦= '((b c f b) (b f c b)) (as-set (run* (p) (cycle° p99-graph 'b p))))
   (⊦= '() (run* (p) (cycle° p99-graph 'g p)))
   (p99 "P82 (*)"
        '("Cycle from a given node" (br)
          "Write a predicate cycle(G,A,P) to find a closed path (cycle) P starting at a given node A in the graph G. The "
          "predicate should return all cycles via backtracking.")
        '("The triangle b c f, in both directions; the edge g-h is no cycle.")
        '("A neighbour B of A and a path from A to B of at least three nodes, closed by the edge back to A.")
        '(cycle°)))

  ((test/P83 _)
   (let ((g '(graph (a b c d e f g h) ((e a b) (e a d) (e b c) (e b e) (e c e) (e d e) (e d f) (e d g) (e e h) (e f g) (e g h))))
         (k4 '(graph (1 2 3 4) ((e 1 2) (e 1 3) (e 1 4) (e 2 3) (e 2 4) (e 3 4)))))
     (⊦= 112 (count* (t) (s-tree° g t)))
     (⊦= 112 (spanning-trees/kirchhoff g))
     (⊦= 16 (count* (t) (s-tree° k4 t)))
     (⊦= '(α) (run* (q) (is-tree° '(graph (a b c) ((e a b) (e b c))))))
     (⊦= '() (run* (q) (is-tree° k4)))
     (⊦= '(α) (run* (q) (is-connected° g)))
     (⊦= '() (run* (q) (is-connected° p99-graph))))
   (p99 "P83 (**)"
        '("Construct all spanning trees" (br)
          "Write a predicate s_tree(Graph,Tree) to construct (by backtracking) all spanning trees of a given graph. With "
          "this predicate, find out how many spanning trees there are for the graph depicted to the left. The data of this "
          "example graph can be found in the file p83.dat. When you have a correct solution for the s_tree/2 predicate, "
          "use it to define two other useful predicates: is_tree(Graph) and is_connected(Graph). Both are five-minutes tasks!")
        '("The graph of the picture, p83.gif: the nodes a to h and the eleven edges a-b, b-c, a-d, b-e, c-e, d-e, d-f, "
          "d-g, f-g, e-h, g-h. It has 112 spanning trees, as Kirchhoff's matrix-tree theorem, computed in plain Scheme, "
          "confirms. K4 has 4" (sup "2") " = 16 spanning trees, as Cayley's formula says.")
        '("Each spanning tree is generated once: the edges are taken in order and each one is kept only when it joins "
          "two components, until N-1 are kept. A graph is a tree when it is its own spanning tree, and connected when "
          "it has one.")
        '(s-tree° s-tree/edges° is-tree° is-connected°)))

  ((test/P84 _)
   (let ((g '(graph (a b c d e f g h) ((e a b 5) (e a d 3) (e b c 2) (e b e 4) (e c e 6) (e d e 7) (e d f 4) (e d g 3) (e e h 5) (e f g 4) (e g h 1)))))
     (⊦= '(22) (run* (s) (fresh° (t) (ms-tree° g t s))))
     (⊦= 22 (apply min (map (λ (t) (apply + (map cadddr (caddr t)))) (run* (t) (s-tree° g t))))))
   (p99 "P84 (**)"
        '("Construct the minimal spanning tree" (br)
          "Write a predicate ms_tree(Graph,Tree,Sum) to construct the minimal spanning tree of a given labelled graph. Hint: "
          "Use the algorithm of Prim. A small modification of the solution of P83 does the trick. The data of the example "
          "graph to the right can be found in the file p84.dat.")
        '("The graph of the picture, p84.gif: the graph of P83 with the weights a-b 5, b-c 2, a-d 3, b-e 4, c-e 6, "
          "d-e 7, d-f 4, d-g 3, f-g 4, e-h 5, g-h 1. The minimal sum 22 is checked against the lightest of its 112 "
          "spanning trees.")
        '("Prim's step is a " (code/inline "findall°") " of the edges crossing the cut, sorted by weight; the tree "
          "grows by the lightest.")
        '(ms-tree° prim° crossing°)))

  ((test/P85 _)
   (let ((g1 '(graph (1 2 3 4 5 6 7 8) ((e 1 5) (e 1 6) (e 1 7) (e 2 5) (e 2 6) (e 2 8) (e 3 5) (e 3 7) (e 3 8) (e 4 6) (e 4 7) (e 4 8))))
         (cube '(graph (1 2 3 4 5 6 7 8) ((e 1 2) (e 1 4) (e 1 5) (e 2 3) (e 2 6) (e 3 4) (e 3 7) (e 4 8) (e 5 6) (e 5 8) (e 6 7) (e 7 8))))
         (two-k4 '(graph (1 2 3 4 5 6 7 8) ((e 1 2) (e 1 3) (e 1 4) (e 2 3) (e 2 4) (e 3 4) (e 5 6) (e 5 7) (e 5 8) (e 6 7) (e 6 8) (e 7 8)))))
     (⊦= 48 (count* (f) (isomorphic° g1 cube f)))
     (⊦= 48 (count* (f) (isomorphic° cube cube f)))
     (⊦= '() (run* (f) (isomorphic° cube two-k4 f))))
   (p99 "P85 (**)"
        '("Graph isomorphism" (br)
          "Two graphs G1(N1,E1) and G2(N2,E2) are isomorphic if there is a bijection f: N1 -> N2 such that for any nodes "
          "X,Y of N1, X and Y are adjacent if and only if f(X) and f(Y) are adjacent. Write a predicate that determines "
          "whether two graphs are isomorphic. Hint: Use an open-ended list to represent the function f.")
        '("K4,4 without a perfect matching is the cube: there are 48 bijections, as many as the cube has symmetries. Two "
          "disjoint K4 are 3-regular on 8 nodes too, and not isomorphic to it.")
        '("f is an association list that grows one node at a time; each new pair is checked against the pairs already "
          "there, so a wrong choice fails before the rest is chosen.")
        '(isomorphic° iso/assign°)))

  ((test/P86 _)
   (⊦= '(3) (run* (d) (degree° p99-graph 'f d)))
   (⊦= '((f b c g h k d)) (run* (ns) (by-degree° p99-graph ns)))
   (let1 (coloring (car (run* (c) (paint° p99-graph c))))
     (⊦= '((b . 2) (c . 3) (d . 1) (f . 1) (g . 1) (h . 2) (k . 2)) coloring)
     (⊨ (every (λ (e) (not (= (cdr (assq (cadr e) coloring)) (cdr (assq (caddr e) coloring))))) (caddr p99-graph))))
   (p99 "P86 (**)"
        '("Node degree and graph coloration" (br)
          "a) Write a predicate degree(Graph,Node,Deg) that determines the degree of a given node." (br)
          "b) Write a predicate that generates a list of all nodes of a graph sorted according to decreasing degree." (br)
          "c) Use Welch-Powell's algorithm to paint the nodes of a graph in such a way that adjacent nodes have different colors.")
        '("Three colors for the graph of the page, which has the triangle b c f; the test checks that no edge joins two "
          "nodes of the same color.")
        '("Each pass of Welch-Powell gives its color to every node left, in order of decreasing degree, that has no "
          "neighbour of that color yet: the check is a soft cut, " (code/inline "if°") ".")
        '(degree° by-degree° paint° paint/color° paint/pass°)))

  ((test/P87 _)
   (⊦= '((b c f k)) (run* (s) (depth-first° p99-graph 'b s)))
   (⊦= '((d)) (run* (s) (depth-first° p99-graph 'd s)))
   (⊦= '((s r u)) (run* (s) (depth-first° '(digraph (r s t u v) ((a s r) (a s u) (a u r) (a u s) (a v u))) 's s)))
   (p99 "P87 (**)"
        '("Depth-first order graph traversal (alternative solution)" (br)
          "Write a predicate that generates a depth-first order graph traversal sequence. The starting point should be "
          "specified, and the output should be a list of nodes that are reachable from this starting point (in depth-first order).")
        '("The neighbours are visited in their sorted order.")
        '("An explicit stack and the list of the visited nodes: a visited node is popped, a new one pushes its neighbours.")
        '(depth-first° dfs°)))

  ((test/P88 _)
   (⊦= '(((b c f k) (d) (g h))) (run* (cs) (components° p99-graph cs)))
   (p99 "P88 (**)"
        '("Connected components (alternative solution)" (br) "Write a predicate that splits a graph into its connected components.")
        '("Three components in the graph of the page, d alone.")
        '("A traversal of P87 from the first node not yet reached gives the next component.")
        '(components° components/rest°)))

  ((test/P89 _)
   (⊦= '() (run* (q) (bipartite° p99-graph)))
   (⊦= '(α) (run* (q) (bipartite° '(graph (b c d f g h k) ((e b f) (e c f) (e f k) (e g h))))))
   (⊦= '(α) (run* (q) (bipartite° '(graph (1 2 3 4 5 6 7 8) ((e 1 2) (e 1 4) (e 1 5) (e 2 3) (e 2 6) (e 3 4) (e 3 7) (e 4 8) (e 5 6) (e 5 8) (e 6 7) (e 7 8))))))
   (p99 "P89 (**)"
        '("Bipartite graphs" (br) "Write a predicate that finds out whether a given graph is bipartite.")
        '("The graph of the page has a triangle; without the edge b-c it is bipartite, and so is the cube.")
        '("The most declarative of the graph problems: every edge posts a disequality between the colors of its ends, "
          "then the colors are chosen between 0 and 1. The constraints prune the choices as they are made.")
        '(bipartite° two-coloring° edges-apart° colors°)))

  ((test/P90 _)
   (let1 (qs (run* (q) (queens° 8 q)))
     (⊦= 92 (length qs))
     (⊦≠ #f (member '(4 2 7 3 6 8 5 1) qs)))
   (⊦= (as-set (run* (q) (queens° 6 q))) (as-set (run* (q) (queens/generate-and-test° 6 q))))
   (p99 "P90 (**)"
        '("Eight queens problem" (br)
          "This is a classical problem in computer science. The objective is to place eight queens on a chessboard so that "
          "no two queens are attacking each other; i.e., no two queens are in the same row, the same column, or on the same "
          "diagonal. Hint: Represent the positions of the queens as a list of numbers 1..N. Example: [4,2,7,3,6,8,5,1] "
          "means that the queen in the first column is in row 4, the queen in the second column is in row 2, etc. Use the "
          "generate-and-test paradigm.")
        '("All 92 solutions, the page's among them. Generate-and-test, a permutation and then the test, gives the same "
          "4 solutions on a 6x6 board.")
        '("The test moves into the generator: each queen is checked against those already placed as soon as its row "
          "is chosen, which is the same search with the failures found earlier.")
        '(queens° place-queens° not-attacked° queens/generate-and-test° permutation° safe°)))

  ((test/P91 _)
   (let* ((valid? (λ (n tour)
                    (and (= (length tour) (* n n))
                         (= (length (delete-duplicates tour)) (* n n))
                         (every (λ (p q) (pair? (run* (z) (jump° n p q)))) tour (cdr tour)))))
          (tour5 (car (run 1 (t) (knights° 5 '(1 / 1) t))))
          (tour8 (car (run 1 (t) (knights° 8 '(1 / 1) t)))))
     (⊨ (valid? 5 tour5))
     (⊨ (valid? 8 tour8))
     (p99 "P91 (**)"
          '("Knight's tour" (br)
            "Another famous problem is this one: How can a knight jump on an NxN chessboard in such a way that it visits "
            "every square exactly once? Hints: Represent the squares by pairs of their coordinates of the form X/Y, where "
            "both X and Y are integers between 1 and N. (Note that '/' is just a convenient functor, not division!) Define "
            "the relation jump(N,X/Y,U/V) to express the fact that a knight can jump from X/Y to U/V on a NxN chessboard. "
            "And finally, represent the solution of our problem as a list of N*N knight positions (the knight's tour).")
          `("A tour of the 5x5 board from 1/1: " ,(string-intersperse (map (λ (p) (conc (car p) "/" (caddr p))) tour5) " ")
            ". The test checks it, and a tour of the 8x8 board, with " (code/inline "jump°") ".")
          '("X/Y is the list " (code/inline "(X / Y)") ". The squares to jump to are tried in the order of Warnsdorff's "
            "rule, fewest onward jumps first, and the next one only when the tour through this one fails: "
            (code/inline "in-order°") " makes Prolog's depth-first order explicit with a soft cut, where fair "
            "interleaving would spread the search over every partial tour.")
          '(jump° knights° knights/from° in-order°))))

  ((test/P92 _)
   (let* ((valid? (λ (edges f)
                    (let ((n (length f)))
                      (and (equal? (sort (map cdr f) <) (iota n 1))
                           (equal? (sort (map (λ (e) (abs (- (cdr (assoc (car e) f)) (cdr (assoc (cadr e) f))))) edges) <) (iota (- n 1) 1))))))
          ; the trees of the pictures p92a.gif and p92b.gif, as test_tree/2 of the solution p92.pl gives them.
          (small '((d a) (a g) (b c) (e f) (b e) (a b)))
          (large '((g a) (i a) (a h) (b a) (k d) (c d) (m q) (p n) (q n) (e q) (e c) (f c) (c a)))
          (f7 (car (run 1 (f) (von-koch° '(a b d g e c f) small f))))
          (f14 (car (run 1 (f) (von-koch° '(c a g i h b d f e k q m n p) large f)))))
     (⊨ (valid? small f7))
     (⊨ (valid? large f14))
     ; the numbering of the picture p92a.gif, and the one that p92.pl answers for the larger tree.
     (⊨ (valid? small '((a . 7) (b . 3) (c . 6) (d . 1) (e . 5) (f . 4) (g . 2))))
     (⊨ (valid? large '((a . 1) (b . 2) (c . 12) (g . 11) (h . 13) (i . 14) (d . 3) (e . 4) (f . 5) (k . 8) (q . 10)
                        (m . 6) (n . 7) (p . 9))))
     (p99 "P92 (***)"
          '("Von Koch's conjecture" (br)
            "Several years ago I met a mathematician who was intrigued by a problem for which he didn't know a solution. "
            "His name was Von Koch, and I don't know whether the problem has been solved since. Anyway the puzzle goes like "
            "this: Given a tree with N nodes (and hence N-1 edges). Find a way to enumerate the nodes from 1 to N and, "
            "accordingly, the edges from 1 to N-1 in such a way, that for each edge K the difference of its node numbers "
            "equals to K. The conjecture is that this is always possible. For small trees the problem is easy to solve by "
            "hand. However, for larger trees, and 14 is already very large, it is extremely difficult to find a solution. "
            "And remember, we don't know for sure whether there is always a solution! Write a predicate that calculates a "
            "numbering scheme for a given tree. What is the solution for the larger tree pictured above?")
          `("The trees of the pictures: the 7 nodes a to g of p92a.gif, whose numbering in the picture is checked too, "
            "and the 14 nodes of p92b.gif. The numbering found for the larger: "
            ,(string-intersperse (map (λ (p) (conc (car p) "=" (cdr p))) (sort f14 (λ (a b) (string<? (symbol->string (car a)) (symbol->string (car b)))))) ", ")
            "; the one of the solution p92.pl is different, and valid as well. The conjecture is the graceful tree "
            "conjecture, still open.")
          '("Nodes take numbers in a given order, the two hubs c and a first; an edge is checked as soon as both ends "
            "have one, against the differences already used. The numbers are tried depth-first with "
            (code/inline "in-order°") ": with fair interleaving the search on 14 nodes did not end within two minutes.")
          '(von-koch° koch/assign°))))

  ((test/P93 _)
   (let1 (eqs (map infix (run* (e) (equation° '(2 3 5 7 11) e))))
     (⊦= 12 (length eqs))
     (⊦≠ #f (member "(((2-3)+5)+7) = 11" eqs))
     (⊦≠ #f (member "2 = (((3*5)+7)/11)" eqs))
     (p99 "P93 (***)"
          '("An arithmetic puzzle" (br)
            "Given a list of integer numbers, find a correct way of inserting arithmetic signs (operators) such that the "
            "result is a correct equation. Example: With the list of numbers [2,3,5,7,11] we can form the equations "
            "2-3+5+7 = 11 or 2 = (3*5+7)/11 (and ten others!).")
          `("Exactly twelve, the two of the page and ten others: " ,(string-intersperse eqs "; ") ".")
          '("The list splits into the two sides, each side into the two operands of an operator, with " (code/inline "append°")
            "; the values are exact rationals, the divisor never zero, and the two sides share one value variable.")
          '(equation° term°))))

  ((test/P94 _)
   (let* ((gs (run* (g) (regular° 6 3 g)))
          (classes (non-isomorphic gs))
          ; N, K and the number of solutions of the table p94.txt, up to N = 6.
          (table '((3 2 1) (4 2 1) (4 3 1) (5 2 1) (5 3 0) (5 4 1) (6 2 2) (6 4 1) (6 5 1))))
     (⊦= 70 (length gs))
     (⊦= 2 (length classes))
     (⊦= (map caddr table) (map (λ (r) (length (non-isomorphic (run* (g) (regular° (car r) (cadr r) g))))) table))
     (⊦= '(α) (run* (q) (bipartite° (car classes))))
     (⊦= '() (run* (q) (bipartite° (cadr classes))))
     (p99 "P94 (***)"
          '("Generate K-regular simple graphs with N nodes" (br)
            "In a K-regular graph all nodes have a degree of K; i.e. the number of edges incident in each node is K. How "
            "many (non-isomorphic!) 3-regular graphs with 6 nodes are there? See also a table of results and a Java applet "
            "that can represent graphs geometrically.")
          '("Two: of the 70 labelled 3-regular graphs on 6 nodes, one class is bipartite, K3,3, and the other is not, "
            "the triangular prism. The other counts of the table p94.txt agree up to N = 6; from N = 7 on there are "
            "hundreds of labelled graphs to sort into classes, too many for a test.")
          '("Each node in turn chooses its missing neighbours with the combinations of P26; the classes are found with "
            "the isomorphism of P85, and told apart with P89.")
          '(regular° regular/from°))))

  ((test/P95 _)
   (⊦= '("one-seven-five") (run* (s) (full-words° 175 s)))
   (⊦= '("zero") (run* (s) (full-words° 0 s)))
   (p99 "P95 (**)"
        '("English number words" (br)
          "On financial documents, like cheques, numbers must sometimes be written in full words. Example: 175 must be "
          "written as one-seven-five. Write a predicate full_words/1 to print (non-negative) integer numbers in full words.")
        '("The relation answers the words, which the caller may print.")
        '("A table of the digits and their names, applied with " (code/inline "maplist°") ".")
        '(full-words° digit-word°)))

  ((test/P96 _)
   (⊦= '(#t #t #t #f #f #f #f) (map (λ (s) (pair? (run* (q) (identifier° (chars s))))) '("Ada_95" "x" "a_b_c" "a__b" "_a" "a_" "9a")))
   (p99 "P96 (**)"
        '("Syntax checker (alternative solution with difference lists)" (br)
          "In a certain programming language (Ada) identifiers are defined by the syntax diagram (railroad chart) opposite. "
          "Transform the syntax diagram into a system of syntax diagrams which do not contain loops; i.e. which are purely "
          "recursive. Using these modified diagrams, write a predicate identifier/1 that can check whether or not a given "
          "string is a legal identifier."
          (code/pre "% identifier(Str) :- Str is a legal identifier"))
        '("The chart of Ada: a letter, then any number of letters or digits, each possibly preceded by one underscore. "
          "So no leading, trailing or double underscore.")
        '("The loop becomes the recursion of " (code/inline "identifier-rest°") ".")
        '(identifier° identifier-rest° letter° letter-or-digit°)))

  ((test/P97 _)
   (⊦= '(((9 3 4 8 2 5 6 1 7) (6 7 2 9 1 4 8 5 3) (5 1 8 6 3 7 9 2 4) (3 2 5 7 4 8 1 6 9) (4 6 9 1 5 3 7 8 2)
          (7 8 1 2 6 9 4 3 5) (1 9 7 5 8 2 3 4 6) (8 5 3 4 7 6 2 9 1) (2 4 6 3 9 1 5 7 8)))
       (run* (s) (sudoku° '((0 0 4 8 0 0 0 1 7) (6 7 0 9 0 0 0 0 0) (5 0 8 0 3 0 0 0 4) (3 0 0 7 4 0 1 0 0) (0 6 9 0 0 0 7 8 0)
                            (0 0 1 0 6 9 0 0 5) (1 0 0 0 8 0 3 0 6) (0 0 0 0 0 6 0 9 1) (2 4 0 0 0 1 5 0 0))
                          s)))
   (p99 "P97 (**)"
        '("Sudoku" (br)
          (code/pre "   Problem statement                 Solution\n\n    .  .  4 | 8  .  . | .  1  7      9  3  4 | 8  2  5 | 6  1  7\n    6  7  . | 9  .  . | .  .  .      6  7  2 | 9  1  4 | 8  5  3\n    5  .  8 | .  3  . | .  .  4      5  1  8 | 6  3  7 | 9  2  4\n    --------+---------+--------      --------+---------+--------\n    3  .  . | 7  4  . | 1  .  .      3  2  5 | 7  4  8 | 1  6  9\n    .  6  9 | .  .  . | 7  8  .      4  6  9 | 1  5  3 | 7  8  2\n    .  .  1 | .  6  9 | .  .  5      7  8  1 | 2  6  9 | 4  3  5\n    --------+---------+--------      --------+---------+--------\n    1  .  . | .  8  . | 3  .  6      1  9  7 | 5  8  2 | 3  4  6\n    .  .  . | .  .  6 | .  9  1      8  5  3 | 4  7  6 | 2  9  1\n    2  4  . | .  .  1 | 5  .  .      2  4  6 | 3  9  1 | 5  7  8")
          "Every spot in the puzzle belongs to a (horizontal) row and a (vertical) column, as well as to one single 3x3 "
          "square (which we call \"square\" for short). At the beginning, some of the spots carry a single-digit number "
          "between 1 and 9. The problem is to fill the missing spots with digits in such a way that every number between "
          "1 and 9 appears exactly once in each row, in each column, and in each square.")
        '("The solution is the page's. Each spot is filled with the first digit that its constraints allow, and the next "
          "one only when the rest fails: with fair interleaving the same search did not end within five minutes.")
        '("The 810 pairs of spots that share a row, a column or a square are posted as disequalities, the constraint "
          "store of microKanren in place of clpfd's " (code/inline "all_distinct/1") "; then the spots are labelled "
          "with " (code/inline "in-order°") ".")
        '(sudoku° fresh-list° given° all-distinct° label-cells°)))

  ((test/P98 _)
   (⊦= '(("_XXX____" "XX_X____" "_XXX__XX" "__XX__XX" "__XXXXXX" "X_XXXXX_" "XXXXXX__" "____X___" "___XX___"))
       (map nonogram-picture (run* (g) (nonogram° '((3) (2 1) (3 2) (2 2) (6) (1 5) (6) (1) (2)) '((1 2) (3 1) (1 5) (7 1) (5) (3) (4) (3)) g))))
   (p99 "P98 (***)"
        '("Nonograms" (br)
          "Around 1994, a certain kind of puzzles was very popular in England. The \"Sunday Telegraph\" newspaper wrote: "
          "\"Nonograms are puzzles from Japan and are currently published each week only in The Sunday Telegraph. Simply "
          "use your logic and skill to complete the grid and reveal a picture or diagram.\" As a Prolog programmer, you are "
          "in a better situation: you can have your computer do the work! Just write a little program ;-). The puzzle goes "
          "like this: Essentially, each row and column of a rectangular bitmap is annotated with the respective lengths of "
          "its distinct strings of occupied cells. The person who solves the puzzle must complete the bitmap given only "
          "these lengths."
          (code/pre "          Problem statement:          Solution:\n\n          |_|_|_|_|_|_|_|_| 3         |_|X|X|X|_|_|_|_| 3\n          |_|_|_|_|_|_|_|_| 2 1       |X|X|_|X|_|_|_|_| 2 1\n          |_|_|_|_|_|_|_|_| 3 2       |_|X|X|X|_|_|X|X| 3 2\n          |_|_|_|_|_|_|_|_| 2 2       |_|_|X|X|_|_|X|X| 2 2\n          |_|_|_|_|_|_|_|_| 6         |_|_|X|X|X|X|X|X| 6\n          |_|_|_|_|_|_|_|_| 1 5       |X|_|X|X|X|X|X|_| 1 5\n          |_|_|_|_|_|_|_|_| 6         |X|X|X|X|X|X|_|_| 6\n          |_|_|_|_|_|_|_|_| 1         |_|_|_|_|X|_|_|_| 1\n          |_|_|_|_|_|_|_|_| 2         |_|_|_|X|X|_|_|_| 2\n           1 3 1 7 5 3 4 3             1 3 1 7 5 3 4 3\n           2 1 5 1                     2 1 5 1")
          "For the example above, the problem can be stated as the two lists [[3],[2,1],[3,2],[2,2],[6],[1,5],[6],[1],[2]] "
          "and [[1,2],[3,1],[1,5],[7,1],[5],[3],[4],[3]] which give the \"solid\" lengths of the rows and columns, "
          "top-to-bottom and left-to-right, respectively. Published puzzles are larger than this example, e.g. 25 x 20, "
          "and apparently always have unique solutions.")
        '("The picture is the page's, and the only one: the relation is run for all its answers.")
        '("A line is a grammar over a list of cells of fixed length; the rows and the columns share the cells, and the "
          "lines with fewer fillings are posted first, so that every later line is filled on cells already partly known.")
        '(nonogram° lines° line° block° blanks°)))

  ((test/P99 _)
   (let ((solve (λ (file) (let1 (d (read-crossword (string-append "p99/" file))) (run* (s) (crossword° (car d) (cadr d) s))))))
     ; the picture p99.gif
     (⊦= '(("PROLOG  E" "E N  N  M" "R LINUX A" "L I F MAC" "  N SQL S" " WEB")) (solve "p99a.dat"))
     ; predefined letters
     (⊦= '(("PROLOG  E" "E N  N  M" "R LINUX A" "L I F MAC" "  N SQL S" " WEB"))
         (run* (s) (crossword° (car (read-crossword "p99/p99a.dat"))
                               '("P.....  ." ". .  .  ." ". L.... ." ". . . ..." "  . ... ." " ...") s)))
     (⊦= '(("P TUEBINGEN TRAUBENZUCKER" "R A       E A         R I  " "O TEMPERAMENT   FORTUNA V" "T T       F       E   N I "
            "EGERIA ZEUS T SAMPAN  K E" "K R         E T   U   E R" "T S WALZER  LIANE MADONNA" "O A A  A  TAL N   U   K  "
            "RELIGION  R   N   R TIARA" "A L G  K  U   I S   I S  " "T   O     E STOIKER L S  " " GRANAT   F   L E  OSTEN "
            "  E     S F     L   I   C" "  G  TURKMENEN VENDETTA H" "  I B N R L     T     T R" " ISEL T U  H STETTIN  T O"
            "S T A E P  I   T    DER N" "E E S R E BRIEFTAUBE  A O" "KARRE T L  T   A    I K G" "U     A    E AAL M  T T R"
            "N ALLENSTEIN  N  I  A I A" "D L    T      K  S  L O P" "EOSIN  USAMBARA SERBIEN H" "  E    H      R  R  E   I"
            "HANNIBAL   MELASSE  NONNE"))
         (solve "p99b.dat"))
     (⊦= '() (solve "p99c.dat"))
     (⊦= '(("BARKASSE REAKTION SIDERIT" "E   N    I   R    I E   A" "T F A AUSTRALIEN  G K   U" "ERRATEN  T   A A BEDANKEN"
            "I A O G  E A N T  L D R U" "L G M O TRANIG A    E A S" "I M I L    P ERLASSEN W  " "G E EKARTE A L I O  T A U"
            "E N  A  E  S   T M    T N" "NATTER  NESSEL A M AZETAT" "     O  T  E E E E R  E E" "GELEISE A  N U TERRIER  R"
            "A    S  K    M     E    S" "R S  ERREGER UEBERALL   T" "A A     L    N    G     A" "NENNER A HAENDEL VERGEBEN"
            "T T    L A        N A   D" "I A BULLAUGEN   M T S    " "E N    E S  E   E U SESAM" "  D    N  OSTEREI R E   A"
            "OBERHAUSEN  Z   S    I  N" "R R    T  L  BESTELLEN  A" "A  VERBERGEN A  E    N  G" "D      I  N  N  R    E  E"
            "EINLADEN  AFRIKANER ANKER"))
         (solve "p99d.dat")))
   (p99 "P99 (***)"
        '("Crossword puzzle" (br)
          "Given an empty (or almost empty) framework of a crossword puzzle and a set of words. The problem is to place the "
          "words into the framework. The particular crossword puzzle is specified in a text file which first lists the "
          "words (one word per line) in an arbitrary order. Then, after an empty line, the crossword framework is defined. "
          "In this framework specification, an empty character location is represented by a dot (.). In order to make the "
          "solution easier, character locations can also contain predefined character values. [...] Words are strings "
          "(character lists) of at least two characters. A horizontal or vertical sequence of character places in the "
          "crossword puzzle framework is called a site. Our problem is to find a compatible way of placing words onto sites. "
          "Hints: (1) The problem is not easy. [...] (3) For efficiency reasons it is important, at least for larger puzzles, "
          "to sort the words and the sites in a particular order. For this part of the problem, the solution of P28 may be very helpful.")
        '("The four files of the page, read from p99/: p99a.dat gives the puzzle of the picture, p99b.dat and p99d.dat "
          "two German puzzles of 59 words on a 25 by 25 framework, and p99c.dat, where KARRE becomes KARREN, has no "
          "solution. The puzzle of the picture is solved once more with two letters, P and L, given in its framework.")
        '("The framework becomes a grid whose empty spots are fresh variables, shared by the horizontal and the vertical "
          "site that cross there; placing a word is unifying it with a site. The solution p99.pl places the words in "
          "the order of " (code/inline "lfsort") " (P28), each on a site of the same order; the same order with "
          (code/inline "in-order°") " solves the German puzzles here in 30 s to 4 minutes. The order is chosen as the "
          "search goes instead: the next site is the one that the fewest remaining words fit, given the letters already "
          "placed, which takes a fraction of a second for each file and proves p99c.dat unsolvable.")
        '(crossword° fill°)))

  )

(unittest/✓ microkanren-p99-suite)
