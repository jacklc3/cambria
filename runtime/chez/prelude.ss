;; Ints, doubles, booleans and strings are native Scheme values. Functions, primitives and
;; resumptions are procedures with a direct entry (x), used where the call is pure, and a CPS entry (x k mk).
(define-record-type cb-unit-rec)
(define cb-unit (make-cb-unit-rec))
(define-record-type cb-pair (fields fst snd))
(define-record-type cb-inl (fields value))
(define-record-type cb-inr (fields value))
(define-record-type cb-list (fields items))
(define-record-type cb-map (fields root count ghosts))
(define-record-type cb-weak (fields root count))
(define-record-type cb-name (fields id))
;; text is the handler's Show output, which the interpreter prints; ops holds #(index kind clause) per
;; operation. native is #f, or the handler with its state in a slot of its frame (Native in Compiler.IR).
(define-record-type cb-handler (fields text ret ops fin native))
;; ret and each clause take the state after their argument, except a clause that keeps the state,
;; whose kind ends in -kept and which is an ordinary in-place clause. mode is applied (start is a thunk for the
;; initial state) or supplied (start maps the value the handle is applied to to the initial state, or
;; is #f for the value itself); after, if any, runs once on the result.
(define-record-type cb-native (fields ret ops mode start after))

(define-record-type cb-pure (fields value))
(define-record-type cb-impure (fields op value))

;; Numbered from 1 in creation order, as Data.Unique's hashUnique is in a fresh process.
(define cb-name-counter 0)
(define (cb-fresh-name)
  (set! cb-name-counter (+ cb-name-counter 1))
  (make-cb-name cb-name-counter))

(define (cb-join sep strs)
  (if (null? strs)
      ""
      (apply string-append
             (car strs)
             (map (lambda (s) (string-append sep s)) (cdr strs)))))

(define (cb-show v)
  (cond
    [(eq? v #t) "True"]
    [(eq? v #f) "False"]
    [(and (integer? v) (exact? v)) (number->string v)]
    [(flonum? v) (cb-show-double v)]
    [(string? v) (cb-show-string v)]
    [(cb-unit-rec? v) "()"]
    [(cb-pair? v)
     (string-append "(" (cb-show (cb-pair-fst v)) ", " (cb-show (cb-pair-snd v)) ")")]
    [(cb-inl? v) (string-append "inl " (cb-show (cb-inl-value v)))]
    [(cb-inr? v) (string-append "inr " (cb-show (cb-inr-value v)))]
    [(cb-name? v) (string-append "<a" (number->string (cb-name-id v)) ">")]
    [(cb-map? v)
     (string-append
      "{"
      (cb-join ", " (map (lambda (e) (string-append (cb-show (cb-entry-key e)) ": " (cb-show (cb-entry-value e))))
                         (cb-map-entries v)))
      "}")]
    [(cb-weak? v)
     (string-append "<weak:" (number->string (cb-weak-count v)) ">")]
    [(cb-list? v) (string-append "[" (cb-join ", " (map cb-show (cb-list-items v))) "]")]
    [(cb-handler? v) (cb-handler-text v)]
    [(procedure? v) (if (eq-hashtable-contains? cb-primitive-procs v) "<primitive>" "<closure>")]
    [else (error 'cb-show "not a Cambria runtime value" v)]))

(define (cb-show-result r)
  (cond
    [(cb-pure? r) (string-append "Pure: " (cb-show (cb-pure-value r)))]
    [(cb-impure? r)
     (string-append "Impure: !" (cb-impure-op r) " " (cb-show (cb-impure-value r)))]
    [else (error 'cb-show-result "not a result" r)]))

(define (cb-string-index s c)
  (let loop ([i 0])
    (cond
      [(= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (loop (+ i 1))])))

;; Returns digits ds and exponent e with x = 0.ds * 10^e, like GHC's floatToDigits. Chez prints
;; the same shortest round-trip digits, and marks subnormals with a |precision suffix.
(define (cb-float-digits x)
  (let* ([printed (number->string x)]
         [s (substring printed 0 (or (cb-string-index printed #\|) (string-length printed)))]
         [epos (cb-string-index s #\e)]
         [mant (if epos (substring s 0 epos) s)]
         [expo (if epos (string->number (substring s (+ epos 1) (string-length s))) 0)]
         [dot (or (cb-string-index mant #\.) (string-length mant))]
         [ds (string-append
              (substring mant 0 dot)
              (if (< dot (string-length mant))
                  (substring mant (+ dot 1) (string-length mant))
                  ""))])
    (let strip ([ds ds] [e (+ dot expo)])
      (cond
        [(and (> (string-length ds) 1) (char=? (string-ref ds 0) #\0))
         (strip (substring ds 1 (string-length ds)) (- e 1))]
        [(and (> (string-length ds) 1)
              (char=? (string-ref ds (- (string-length ds) 1)) #\0))
         (strip (substring ds 0 (- (string-length ds) 1)) e)]
        [else (values ds e)]))))

;; GHC's show for Double: fixed notation when 0.1 <= x < 10^7, otherwise d.ddde<n>.
(define (cb-show-double x)
  (cond
    [(nan? x) "NaN"]
    [(infinite? x) (if (> x 0.0) "Infinity" "-Infinity")]
    [(or (< x 0.0) (eqv? x -0.0)) (string-append "-" (cb-show-double (- x)))]
    [(= x 0.0) "0.0"]
    [else
     (let-values ([(ds e) (cb-float-digits x)])
       (let ([n (string-length ds)])
         (if (or (< e 0) (> e 7))
             (string-append
              (substring ds 0 1)
              "."
              (if (= n 1) "0" (substring ds 1 n))
              "e"
              (number->string (- e 1)))
             (cond
               [(= e 0) (string-append "0." ds)]
               [(<= n e) (string-append ds (make-string (- e n) #\0) ".0")]
               [else (string-append (substring ds 0 e) "." (substring ds e n))]))))]))

;; GHC's escape names for control characters, with \a \b \t \n \v \f \r taking their short forms.
(define cb-ascii-names
  '#("NUL" "SOH" "STX" "ETX" "EOT" "ENQ" "ACK" "a" "b" "t" "n" "v" "f" "r" "SO" "SI"
     "DLE" "DC1" "DC2" "DC3" "DC4" "NAK" "SYN" "ETB" "CAN" "EM" "SUB" "ESC"
     "FS" "GS" "RS" "US"))

(define (cb-ascii-digit? c)
  (and (char>=? c #\0) (char<=? c #\9)))

;; GHC's show for String: \& separates a numeric escape from a following digit, and \SO from a following H.
(define (cb-show-string s)
  (let loop ([cs (string->list s)] [acc '("\"")])
    (if (null? cs)
        (apply string-append (reverse (cons "\"" acc)))
        (let* ([c (car cs)]
               [n (char->integer c)]
               [next (if (null? (cdr cs)) #f (cadr cs))]
               [piece
                (cond
                  [(char=? c #\") "\\\""]
                  [(char=? c #\\) "\\\\"]
                  [(> n 127)
                   (string-append "\\" (number->string n)
                                  (if (and next (cb-ascii-digit? next)) "\\&" ""))]
                  [(= n 127) "\\DEL"]
                  [(>= n 32) (string c)]
                  [(= n 14) (if (and next (char=? next #\H)) "\\SO\\&" "\\SO")]
                  [else (string-append "\\" (vector-ref cb-ascii-names n))])])
          (loop (cdr cs) (cons piece acc))))))

;; --random-tape FILE: one double per line, drawn in order and cycled, exactly as cambria --random-tape draws them.
(define (cb-read-tape file)
  (call-with-input-file file
    (lambda (port)
      (let loop ([acc '()])
        (let ([line (get-line port)])
          (cond
            [(eof-object? line) (list->vector (reverse acc))]
            [(string=? line "") (loop acc)]
            [else (loop (cons (exact->inexact (string->number line)) acc))]))))))

(define cb-random-tape
  (let loop ([args (command-line-arguments)])
    (cond
      [(or (null? args) (null? (cdr args))) #f]
      [(string=? (car args) "--random-tape") (cb-read-tape (cadr args))]
      [else (loop (cdr args))])))

(define cb-tape-position 0)

(define (cb-random)
  (if cb-random-tape
      (let ([x (vector-ref cb-random-tape cb-tape-position)])
        (set! cb-tape-position (mod (+ cb-tape-position 1) (vector-length cb-random-tape)))
        x)
      (random 1.0)))

(define (cb-flip) (< (cb-random) 0.5))
(define (cb-bernoulli p) (< (cb-random) p))
(define (cb-uniform) (cb-random))

(define (cb-error . parts)
  (error 'cambria (apply string-append parts)))

(define (cb-equal-lists? eq xs ys)
  (cond
    [(null? xs) (null? ys)]
    [(null? ys) #f]
    [else (and (eq (car xs) (car ys)) (cb-equal-lists? eq (cdr xs) (cdr ys)))]))

(define (cb-equal-entries? a b)
  (and (cb-equal? (cb-entry-key a) (cb-entry-key b)) (cb-equal? (cb-entry-value a) (cb-entry-value b))))

;; The interpreter's Eq Value: structural on ground values, names, maps and lists, and False for everything else.
(define (cb-equal? a b)
  (cond
    [(flonum? a) (and (flonum? b) (fl= a b))]
    [(number? a) (and (number? b) (exact? b) (= a b))]
    [(boolean? a) (eq? a b)]
    [(string? a) (and (string? b) (string=? a b))]
    [(cb-unit-rec? a) (cb-unit-rec? b)]
    [(cb-pair? a)
     (and (cb-pair? b)
          (cb-equal? (cb-pair-fst a) (cb-pair-fst b))
          (cb-equal? (cb-pair-snd a) (cb-pair-snd b)))]
    [(cb-inl? a) (and (cb-inl? b) (cb-equal? (cb-inl-value a) (cb-inl-value b)))]
    [(cb-inr? a) (and (cb-inr? b) (cb-equal? (cb-inr-value a) (cb-inr-value b)))]
    [(cb-name? a) (and (cb-name? b) (= (cb-name-id a) (cb-name-id b)))]
    [(cb-map? a)
     (and (cb-map? b)
          (fx= (cb-map-size a) (cb-map-size b))
          (cb-equal-lists? cb-equal-entries? (cb-map-entries a) (cb-map-entries b)))]
    [(cb-list? a)
     (and (cb-list? b) (cb-equal-lists? cb-equal? (cb-list-items a) (cb-list-items b)))]
    [else #f]))

(define cb-primitive-procs (make-weak-eq-hashtable))

;; Prints as a closure, as fst and snd do in the interpreter.
(define (cb-function f)
  (case-lambda [(x) (f x)] [(x k mk) (k (f x) mk)]))

(define (cb-unary f)
  (let ([p (cb-function f)])
    (eq-hashtable-set! cb-primitive-procs p #t)
    p))

(define (cb-binary f)
  (cb-unary (lambda (p) (f (cb-pair-fst p) (cb-pair-snd p)))))

;; A persistent hash array mapped trie. A node's bitmap marks which of the 32 slots for the next 5
;; hash bits are used, and its vector holds them in slot order, each an entry or a subnode. Every
;; subnode holds at least two entries, and keys whose hashes agree on all bits share a collision node.
(define-record-type cb-node (fields bitmap slots))
(define-record-type cb-collision (fields hash entries))
(define-record-type cb-entry (fields hash key value stamp))

(define cb-hash-bits 60)
(define cb-hash-mask (- (expt 2 cb-hash-bits) 1))
(define cb-empty-node (make-cb-node 0 '#()))

(define (cb-slot-bit h shift)
  (fxsll 1 (fxand (fxsrl h shift) 31)))

(define (cb-slot-index bitmap bit)
  (fxbit-count (fxand bitmap (fx- bit 1))))

(define (cb-vector-insert v i x)
  (let* ([n (vector-length v)] [w (make-vector (fx+ n 1) x)])
    (do ([j 0 (fx+ j 1)]) ((fx= j i)) (vector-set! w j (vector-ref v j)))
    (do ([j i (fx+ j 1)]) ((fx= j n)) (vector-set! w (fx+ j 1) (vector-ref v j)))
    w))

(define (cb-vector-replace v i x)
  (let ([w (vector-copy v)])
    (vector-set! w i x)
    w))

(define (cb-vector-delete v i)
  (let* ([n (fx- (vector-length v) 1)] [w (make-vector n)])
    (do ([j 0 (fx+ j 1)]) ((fx= j i)) (vector-set! w j (vector-ref v j)))
    (do ([j i (fx+ j 1)]) ((fx= j n)) (vector-set! w j (vector-ref v (fx+ j 1))))
    w))

(define (cb-hamt-find node h key same?)
  (let loop ([node node] [shift 0])
    (if (cb-collision? node)
        (find (lambda (e) (same? (cb-entry-key e) key)) (cb-collision-entries node))
        (let ([bit (cb-slot-bit h shift)] [bitmap (cb-node-bitmap node)])
          (and (not (fx= 0 (fxand bitmap bit)))
               (let ([child (vector-ref (cb-node-slots node) (cb-slot-index bitmap bit))])
                 (if (cb-entry? child)
                     (and (fx= (cb-entry-hash child) h) (same? (cb-entry-key child) key) child)
                     (loop child (fx+ shift 5)))))))))

;; A subnode holding two entries with distinct keys that agree on the hash bits below shift.
(define (cb-hamt-pair a b shift)
  (if (fx>= shift cb-hash-bits)
      (make-cb-collision (cb-entry-hash a) (list a b))
      (let ([ia (fxand (fxsrl (cb-entry-hash a) shift) 31)]
            [ib (fxand (fxsrl (cb-entry-hash b) shift) 31)])
        (cond
          [(fx= ia ib) (make-cb-node (fxsll 1 ia) (vector (cb-hamt-pair a b (fx+ shift 5))))]
          [(fx< ia ib) (make-cb-node (fxior (fxsll 1 ia) (fxsll 1 ib)) (vector a b))]
          [else (make-cb-node (fxior (fxsll 1 ia) (fxsll 1 ib)) (vector b a))]))))

;; Returns the new trie and whether e replaced an entry with an equal key.
(define (cb-hamt-insert node e same?)
  (let ([h (cb-entry-hash e)] [key (cb-entry-key e)])
    (let ins ([node node] [shift 0])
      (if (cb-collision? node)
          (let* ([entries (cb-collision-entries node)]
                 [others (remp (lambda (x) (same? (cb-entry-key x) key)) entries)])
            (values (make-cb-collision h (cons e others))
                    (not (fx= (length others) (length entries)))))
          (let* ([bit (cb-slot-bit h shift)]
                 [bitmap (cb-node-bitmap node)]
                 [slots (cb-node-slots node)]
                 [i (cb-slot-index bitmap bit)])
            (if (fx= 0 (fxand bitmap bit))
                (values (make-cb-node (fxior bitmap bit) (cb-vector-insert slots i e)) #f)
                (let ([child (vector-ref slots i)])
                  (cond
                    [(not (cb-entry? child))
                     (let-values ([(sub replaced) (ins child (fx+ shift 5))])
                       (values (make-cb-node bitmap (cb-vector-replace slots i sub)) replaced))]
                    [(and (fx= (cb-entry-hash child) h) (same? (cb-entry-key child) key))
                     (values (make-cb-node bitmap (cb-vector-replace slots i e)) #t)]
                    [else
                     (values (make-cb-node bitmap
                                           (cb-vector-replace slots i (cb-hamt-pair child e (fx+ shift 5))))
                             #f)]))))))))

;; Below the root, a node left with a single entry is replaced by that entry.
(define (cb-hamt-shrink bitmap slots shift)
  (if (and (fx> shift 0) (fx= (vector-length slots) 1) (cb-entry? (vector-ref slots 0)))
      (vector-ref slots 0)
      (make-cb-node bitmap slots)))

;; Returns node itself when no entry has an equal key.
(define (cb-hamt-remove node h key same?)
  (let del ([node node] [shift 0])
    (if (cb-collision? node)
        (let* ([entries (cb-collision-entries node)]
               [others (remp (lambda (x) (same? (cb-entry-key x) key)) entries)])
          (cond
            [(fx= (length others) (length entries)) node]
            [(null? (cdr others)) (car others)]
            [else (make-cb-collision h others)]))
        (let* ([bit (cb-slot-bit h shift)]
               [bitmap (cb-node-bitmap node)]
               [slots (cb-node-slots node)]
               [i (cb-slot-index bitmap bit)])
          (if (fx= 0 (fxand bitmap bit))
              node
              (let ([child (vector-ref slots i)])
                (if (cb-entry? child)
                    (if (and (fx= (cb-entry-hash child) h) (same? (cb-entry-key child) key))
                        (cb-hamt-shrink (fxxor bitmap bit) (cb-vector-delete slots i) shift)
                        node)
                    (let ([sub (del child (fx+ shift 5))])
                      (if (eq? sub child)
                          node
                          (cb-hamt-shrink bitmap (cb-vector-replace slots i sub) shift))))))))))

(define (cb-hamt-fold f acc node)
  (cond
    [(cb-entry? node) (f node acc)]
    [(cb-collision? node) (fold-left (lambda (acc e) (f e acc)) acc (cb-collision-entries node))]
    [else
     (let ([slots (cb-node-slots node)])
       (let loop ([i 0] [acc acc])
         (if (fx= i (vector-length slots))
             acc
             (loop (fx+ i 1) (cb-hamt-fold f acc (vector-ref slots i))))))]))

;; A hash consistent with cb-equal?, or #f for a value cb-equal? to nothing, itself included: one
;; containing NaN, a closure, a weak map or anything else the interpreter's Eq Value rejects.
(define (cb-hash-mix h x)
  (fxxor (fxsll (fxand h (fxsrl cb-hash-mask 7)) 7) (fxsrl h (fx- cb-hash-bits 7)) x))

(define (cb-hash v)
  (cond
    [(eq? v #t) 1]
    [(eq? v #f) 2]
    [(fixnum? v) (fxand v cb-hash-mask)]
    [(flonum? v)
     (cond
       [(nan? v) #f]
       [(fl= v 0.0) 3]
       [else (fxand (equal-hash v) cb-hash-mask)])]
    [(and (integer? v) (exact? v)) (logand v cb-hash-mask)]
    [(string? v) (fxand (string-hash v) cb-hash-mask)]
    [(cb-unit-rec? v) 4]
    [(cb-pair? v)
     (let ([a (cb-hash (cb-pair-fst v))])
       (and a
            (let ([b (cb-hash (cb-pair-snd v))])
              (and b (cb-hash-mix (cb-hash-mix 5 a) b)))))]
    [(cb-inl? v) (let ([a (cb-hash (cb-inl-value v))]) (and a (cb-hash-mix 6 a)))]
    [(cb-inr? v) (let ([a (cb-hash (cb-inr-value v))]) (and a (cb-hash-mix 7 a)))]
    [(cb-name? v) (cb-hash-mix 8 (cb-name-id v))]
    [(cb-list? v)
     (let loop ([xs (cb-list-items v)] [h 9])
       (if (null? xs)
           h
           (let ([a (cb-hash (car xs))]) (and a (loop (cdr xs) (cb-hash-mix h a))))))]
    ;; Order-insensitive, which equal maps, having the same entries, respect.
    [(cb-map? v)
     (and (null? (cb-map-ghosts v))
          (call/1cc
           (lambda (return)
             (cb-hamt-fold
              (lambda (e acc)
                (let ([x (cb-hash (cb-entry-value e))])
                  (if x (fxxor acc (cb-hash-mix (cb-entry-hash e) x)) (return #f))))
              10
              (cb-map-root v)))))]
    [else #f]))

;; A map's entries are ordered by stamp, newest first, which is the order of the interpreter's
;; association list. Stamps come from one counter, so every map's entries are stamped in the order
;; they were inserted along its history. Ghosts are entries whose keys have no hash: they never match
;; a key, so they are kept in a list beside the trie.
(define cb-stamp-counter 0)

(define (cb-next-stamp)
  (set! cb-stamp-counter (+ cb-stamp-counter 1))
  cb-stamp-counter)

(define cb-empty-map (make-cb-map cb-empty-node 0 '()))

(define (cb-map-size m)
  (fx+ (cb-map-count m) (length (cb-map-ghosts m))))

(define (cb-map-entries m)
  (list-sort (lambda (a b) (> (cb-entry-stamp a) (cb-entry-stamp b)))
             (cb-hamt-fold cons (cb-map-ghosts m) (cb-map-root m))))

(define (cb-map-find k m)
  (let ([h (cb-hash k)])
    (and h (cb-hamt-find (cb-map-root m) h k cb-equal?))))

(define (cb-map-insert k v m)
  (let* ([h (cb-hash k)] [e (make-cb-entry h k v (cb-next-stamp))])
    (if h
        (let-values ([(root replaced) (cb-hamt-insert (cb-map-root m) e cb-equal?)])
          (make-cb-map root (if replaced (cb-map-count m) (fx+ (cb-map-count m) 1)) (cb-map-ghosts m)))
        (make-cb-map (cb-map-root m) (cb-map-count m) (cons e (cb-map-ghosts m))))))

(define (cb-map-remove k m)
  (let ([h (cb-hash k)])
    (if h
        (let ([root (cb-hamt-remove (cb-map-root m) h k cb-equal?)])
          (if (eq? root (cb-map-root m))
              m
              (make-cb-map root (fx- (cb-map-count m) 1) (cb-map-ghosts m))))
        m)))

;; Weak maps are keyed by name, as the interpreter's Data.Map Unique is, and print only their size.
(define cb-empty-weak (make-cb-weak cb-empty-node 0))

(define (cb-same-name? a b)
  (fx= (cb-name-id a) (cb-name-id b)))

(define (cb-weak-find a w)
  (cb-hamt-find (cb-weak-root w) (cb-name-id a) a cb-same-name?))

(define (cb-weak-insert a v w)
  (let-values ([(root replaced)
                (cb-hamt-insert (cb-weak-root w) (make-cb-entry (cb-name-id a) a v 0) cb-same-name?)])
    (make-cb-weak root (if replaced (cb-weak-count w) (fx+ (cb-weak-count w) 1)))))

(define (cb-weak-remove a w)
  (let ([root (cb-hamt-remove (cb-weak-root w) (cb-name-id a) a cb-same-name?)])
    (if (eq? root (cb-weak-root w))
        w
        (make-cb-weak root (fx- (cb-weak-count w) 1)))))

;; The implementations of the primitives, which compiled code also calls directly.
(define (cb-divide x y) (/ (inexact x) (inexact y)))
;; Haskell's div and mod: floor division, so the remainder takes the divisor's sign.
(define (cb-mod x y) (if (eqv? y 0) (cb-error "divide by zero") (modulo x y)))
(define (cb-div x y) (quotient (- x (cb-mod x y)) y))
(define (cb-and x y) (and x y))
(define (cb-or x y) (or x y))
(define (cb-not-equal? x y) (not (cb-equal? x y)))
(define (cb-hash-name a) (number->string (cb-name-id a)))
(define (cb-insert kv m) (cb-map-insert (cb-pair-fst kv) (cb-pair-snd kv) m))
(define (cb-lookup k m)
  (let ([e (cb-map-find k m)])
    (if e (cb-entry-value e) (cb-error "Key not found in map: " (cb-show k)))))
(define (cb-member k m) (and (cb-map-find k m) #t))
(define (cb-winsert av w) (cb-weak-insert (cb-pair-fst av) (cb-pair-snd av) w))
(define (cb-wlookup a w)
  (let ([e (cb-weak-find a w)])
    (if e (cb-entry-value e) (cb-error "Entry not found in weak map: " (cb-show a)))))
(define (cb-wmember a w) (and (cb-weak-find a w) #t))
(define (cb-cons x xs) (make-cb-list (cons x (cb-list-items xs))))
(define (cb-null xs) (null? (cb-list-items xs)))
(define (cb-uncons xs)
  (let ([items (cb-list-items xs)])
    (if (null? items)
        (make-cb-inl cb-unit)
        (make-cb-inr (make-cb-pair (car items) (make-cb-list (cdr items)))))))
(define (cb-absurd _) (cb-error "absurd: applied to a value of type Void"))
(define (cb-matchfail _) (cb-error "Pattern match failure: no case matched"))

;; Keyed by the names of Primitives.primitives; aliases are resolved by the compiler.
(define cb-primitives
  (list
   (cons "+" (cb-binary +))
   (cons "-" (cb-binary -))
   (cons "*" (cb-binary *))
   (cons "max" (cb-binary max))
   (cons "div" (cb-binary cb-div))
   (cons "mod" (cb-binary cb-mod))
   (cons "/" (cb-binary cb-divide))
   (cons "++" (cb-binary string-append))
   (cons "<" (cb-binary <))
   (cons ">" (cb-binary >))
   (cons "<=" (cb-binary <=))
   (cons ">=" (cb-binary >=))
   (cons "&&" (cb-binary cb-and))
   (cons "||" (cb-binary cb-or))
   (cons "==" (cb-binary cb-equal?))
   (cons "/=" (cb-binary cb-not-equal?))
   (cons "hash" (cb-unary cb-hash-name))
   (cons "fst" (cb-function cb-pair-fst))
   (cons "snd" (cb-function cb-pair-snd))
   (cons "insert" (cb-binary cb-insert))
   (cons "remove" (cb-binary cb-map-remove))
   (cons "lookup" (cb-binary cb-lookup))
   (cons "member" (cb-binary cb-member))
   (cons "winsert" (cb-binary cb-winsert))
   (cons "wremove" (cb-binary cb-weak-remove))
   (cons "wlookup" (cb-binary cb-wlookup))
   (cons "wmember" (cb-binary cb-wmember))
   (cons "::" (cb-binary cb-cons))
   (cons "null" (cb-unary cb-null))
   (cons "_uncons" (cb-unary cb-uncons))
   (cons "absurd" (cb-unary cb-absurd))
   (cons "_matchfail" (cb-unary cb-matchfail))
   (cons "[]" (make-cb-list '()))
   (cons "empty" cb-empty-map)
   (cons "wempty" cb-empty-weak)))

(define (cb-primitive name)
  (let ([p (assoc name cb-primitives)])
    (if p (cdr p) (cb-error "no primitive " name))))

(define (cb-read-line)
  (let ([line (get-line (current-input-port))])
    (if (eof-object? line) (cb-error "Prelude.getLine: end of file") line)))

;; The operations of Interpreter.Runtime.opHandlers, each taking the operation's argument.
(define cb-top-level-ops
  (list
   (cons 'fresh (lambda (_) (cb-fresh-name)))
   (cons 'gc (lambda (_) (cb-error "!gc is not supported in compiled code")))
   (cons 'print (lambda (s) (display s) (newline) cb-unit))
   (cons 'read (lambda (_) (cb-read-line)))
   (cons 'flip (lambda (_) (cb-flip)))
   (cons 'bernoulli (lambda (p) (cb-bernoulli p)))
   (cons 'uniform (lambda (_) (cb-uniform)))))

;; mk lists the elements of the continuation outside the nearest handler, innermost first, down to
;; the top level. Each element holds the evidence in effect directly above it: a vector from an
;; operation's index to the procedure (v k mk) that performs it there, so an operation is one lookup.
(define-record-type cb-elem (fields ev))
;; A handler's frame. marker names the installation and is kept when the frame is reinstated; k is the
;; continuation outside the handler and below the evidence outside it.
;; Only a native frame's k is ever set, when the first resumption of a capture takes the frame over.
(define-record-type cb-frame (parent cb-elem) (fields marker handler (mutable k) below))
;; The operation suspended by an in-place clause, which k resumes. Its evidence is the evidence
;; outside the clause's handler owner, so the clause sees only the handlers outside its own.
(define-record-type cb-under (parent cb-elem) (fields k owner))
;; The elements of the list start up to the cell stop, standing as one element; bottom is the
;; evidence directly below them.
(define-record-type cb-slice (parent cb-elem) (sealed #t) (fields start stop bottom))
;; A frame of a native handler, with the state of this copy of the frame. The copy's evidence reads and
;; writes its own state, so the resumptions of a capture after the first reinstate new copies rather
;; than share it, and the frames inside get evidence for the new copies. A slice in the continuation
;; never holds one.
(define-record-type cb-sframe (parent cb-frame) (sealed #t) (fields (mutable state)))
;; The operation suspended by an in-place clause of the native frame frame. The clause returns the
;; value and the new state of frame as a pair.
(define-record-type cb-sunder (parent cb-under) (sealed #t) (fields frame))
;; A native frame in a captured continuation, with its state and outer continuation at the capture.
(define-record-type cb-saved (fields frame state k))

(define (cb-id v mk) v)

;; The continuation and evidence for running effectful code from a pure call: no operation reaches them.
(define cb-pure-mk #f)

;; general clauses capture the continuation; pure and in-place ones are tail-resumptive and run at the
;; operation, the in-place one under an element that makes a capture inside it include the operation.
;; A select clause also runs at the operation, and calls cb-escape where it abandons the continuation.
(define (cb-entry kind clause marker below i)
  (case kind
    [(general) (lambda (v k mk) (cb-yield marker i clause v k mk))]
    [(pure) (lambda (v k mk) (k (clause v) mk))]
    [(select) (lambda (v k mk) (clause v k mk marker))]
    [else (lambda (v k mk) (clause v cb-return (cons (make-cb-under below k marker) mk)))]))

(define (cb-make-frame h marker k mk)
  (let* ([below (cb-elem-ev (car mk))]
         [ev (vector-copy below)])
    (for-each
     (lambda (c)
       (let ([i (vector-ref c 0)])
         (vector-set! ev i (cb-entry (vector-ref c 1) (vector-ref c 2) marker below i))))
     (cb-handler-ops h))
    (make-cb-frame ev marker h k below)))

;; A general clause of a native handler yields to its frame itself rather than to the marker, which its
;; other copies share.
(define (cb-state-entry kind clause frame below i)
  (case kind
    [(general) (lambda (v k mk) (cb-yield frame i clause v k mk))]
    [(select) (lambda (v k mk) (clause v (cb-sframe-state frame) k mk frame))]
    [(pure-kept) (cb-entry 'pure clause (cb-frame-marker frame) below i)]
    [(inplace-kept) (cb-entry 'inplace clause (cb-frame-marker frame) below i)]
    [(pure) (lambda (v k mk)
              (let-values ([(x s) (clause v (cb-sframe-state frame))])
                (cb-sframe-state-set! frame s)
                (k x mk)))]
    [else (lambda (v k mk)
            (clause v (cb-sframe-state frame) cb-return
                    (cons (make-cb-sunder below k (cb-frame-marker frame) frame) mk)))]))

(define (cb-make-sframe h marker k mk state)
  (let* ([below (cb-elem-ev (car mk))]
         [ev (vector-copy below)]
         [frame (make-cb-sframe ev marker h k below state)])
    (for-each
     (lambda (c)
       (let ([i (vector-ref c 0)])
         (vector-set! ev i (cb-state-entry (vector-ref c 1) (vector-ref c 2) frame below i))))
     (cb-native-ops (cb-handler-native h)))
    frame))

(define (cb-install-native h state k mk)
  (cons (cb-make-sframe h (cons #f #f) k mk state) mk))

;; finally runs outside its handler, so a continuation captured by the handler's clauses never includes it.
(define (cb-install h k mk)
  (let ([n (cb-handler-native h)])
    (if (and n (eq? (cb-native-mode n) 'applied))
        (let ([after (cb-native-after n)])
          (cb-install-native h ((cb-native-start n)) (if after (lambda (r mk) (after r k mk)) k) mk))
        (let ([fin (cb-handler-fin h)])
          (cons (cb-make-frame h (cons #f #f) (if fin (lambda (x mk) (fin x k mk)) k) mk) mk)))))

;; A handle whose result is applied at once to v.
(define (cb-install-from h v k mk)
  (let ([n (cb-handler-native h)])
    (if (and n (eq? (cb-native-mode n) 'supplied))
        (let ([start (cb-native-start n)] [after (cb-native-after n)])
          (cb-install-native h (if start (start v) v) (if after (lambda (r mk) (after v r k mk)) k) mk))
        (cb-install h (lambda (g mk) (g v k mk)) mk))))

(define (cb-unslice mk)
  (let* ([s (car mk)]
         [start (cb-slice-start s)]
         [next (cdr start)])
    (cons (car start)
          (if (eq? next (cb-slice-stop s))
              (cdr mk)
              (cons (make-cb-slice (cb-elem-ev (car next)) next (cb-slice-stop s) (cb-slice-bottom s))
                    (cdr mk))))))

;; Ends the computation under the innermost element: a handler's return clause, or the resumption of an in-place operation.
(define (cb-return v mk)
  (let ([e (car mk)])
    (cond
      [(cb-sunder? e)
       (cb-sframe-state-set! (cb-sunder-frame e) (cb-pair-snd v))
       ((cb-under-k e) (cb-pair-fst v) (cdr mk))]
      [(cb-under? e) ((cb-under-k e) v (cdr mk))]
      [(cb-sframe? e)
       ((cb-native-ret (cb-handler-native (cb-frame-handler e))) v (cb-sframe-state e) (cb-frame-k e) (cdr mk))]
      [(cb-frame? e) ((cb-handler-ret (cb-frame-handler e)) v (cb-frame-k e) (cdr mk))]
      [else (cb-return v (cb-unslice mk))])))

;; inner lists the elements walked, outermost first; they become one slice ending at frame.
(define (cb-pack inner frame)
  (cond
    [(null? inner) #f]
    [(null? (cdr inner)) (car inner)]
    [else
     (let* ([stop (list frame)]
            [start (fold-left (lambda (cells e) (cons e cells)) stop inner)])
       (make-cb-slice (cb-elem-ev (car start)) start stop (cb-elem-ev frame)))]))

;; Captures the continuation up to the frame target, or the frame marked target. Op i's evidence passes
;; unchanged through a slice that holds no handler for it, so the walk steps over such a slice whole.
;; The states of native frames are saved at the capture, and each resumption starts from them.
(define (cb-yield target i clause v k mk)
  (let walk ([mk mk] [inner '()] [native #f])
    (let ([e (car mk)])
      (cond
        [(and (cb-frame? e) (or (eq? e target) (eq? (cb-frame-marker e) target)))
         (cond
           [(and (cb-sframe? e) (null? inner))
            (clause v (cb-sframe-state e) (cb-own-resumption k e) (cb-frame-k e) (cdr mk))]
           [(cb-sframe? e)
            (clause v (cb-sframe-state e) (cb-saved-resumption k inner e) (cb-frame-k e) (cdr mk))]
           [(not native) (clause v (cb-resumption k (cb-pack inner e) e) (cb-frame-k e) (cdr mk))]
           [(and (null? (cdr inner)) (cb-sframe? (car inner)))
            (clause v (cb-one-resumption k (car inner) e) (cb-frame-k e) (cdr mk))]
           [else (clause v (cb-saved-resumption k inner e) (cb-frame-k e) (cdr mk))])]
        [(and (cb-slice? e)
              (not (eq? (vector-ref (cb-elem-ev e) i) (vector-ref (cb-slice-bottom e) i))))
         (walk (cb-unslice mk) inner native)]
        [else (walk (cdr mk) (cons e inner) (or native (cb-sframe? e) (cb-sunder? e)))]))))

;; The continuation outside the frame target, or the frame marked target, and the elements beyond it,
;; for a clause of op i that never resumes: the elements up to the frame are dropped, with the states
;; of any native frames among them, as a capture that is never resumed drops them.
(define (cb-escape target i mk)
  (let walk ([mk mk])
    (let ([e (car mk)])
      (cond
        [(and (cb-frame? e) (or (eq? e target) (eq? (cb-frame-marker e) target)))
         (values (cb-frame-k e) (cdr mk))]
        [(and (cb-slice? e)
              (not (eq? (vector-ref (cb-elem-ev e) i) (vector-ref (cb-slice-bottom e) i))))
         (walk (cb-unslice mk))]
        [else (walk (cdr mk))]))))

;; cb-saved-resumption for a capture whose only inner element is the native frame s.
(define (cb-one-resumption k s frame)
  (let ([state (cb-sframe-state s)] [sk (cb-frame-k s)] [owned #t])
    (letrec ([self
              (case-lambda
                [(v k2 mk2)
                 (if (and owned (eq? (cb-elem-ev (car mk2)) (cb-frame-below frame)))
                     (begin
                       (set! owned #f)
                       (cb-sframe-state-set! s state)
                       (cb-frame-k-set! s sk)
                       (k v (cons s (cons (make-cb-frame (cb-elem-ev frame) (cb-frame-marker frame) (cb-frame-handler frame)
                                                         k2 (cb-frame-below frame))
                                          mk2))))
                     (let ([mk (cons (cb-remake-frame frame k2 mk2) mk2)])
                       (k v (cons (cb-make-sframe (cb-frame-handler s) (cb-frame-marker s) sk mk state) mk))))]
                [(v) (self v cb-id cb-pure-mk)])])
      self)))

;; inner lists the elements walked, outermost first; the result lists them flattened, outermost first.
(define (cb-snapshot inner)
  (map (lambda (e) (if (cb-sframe? e) (make-cb-saved e (cb-sframe-state e) (cb-frame-k e)) e))
       (if (exists cb-slice? inner)
           (reverse (fold-left (lambda (acc e) (cb-frames e acc)) '() inner))
           inner)))

;; The resumption of a capture up to frame whose elements inner include a native frame, or of a capture
;; by a native frame, whose resumption takes the value and the new state as a pair. Until the captured
;; objects are reinstated they are nowhere else, so the first resumption under the evidence they were
;; captured under takes them over, with their states set back to the snapshot; any other reinstates
;; new copies made from the snapshot.
(define (cb-saved-resumption k inner frame)
  (let ([saved (cb-snapshot inner)] [owned #t])
    (letrec ([self
              (case-lambda
                [(v k2 mk2)
                 (let ([native (cb-sframe? frame)]
                       [reuse (and owned (eq? (cb-elem-ev (car mk2)) (cb-frame-below frame)))])
                   (when reuse (set! owned #f))
                   (k (if native (cb-pair-fst v) v)
                      (if reuse
                          (cb-take-over inner saved frame (and native (cb-pair-snd v)) k2 mk2)
                          (cb-rebuild saved
                                      (cons (if native
                                                (cb-make-sframe (cb-frame-handler frame) (cb-frame-marker frame)
                                                                k2 mk2 (cb-pair-snd v))
                                                (cb-remake-frame frame k2 mk2))
                                            mk2)))))]
                [(v) (self v cb-id cb-pure-mk)])])
      self)))

;; cb-saved-resumption for a capture by a native frame with nothing inside it.
(define (cb-own-resumption k frame)
  (let ([owned #t])
    (letrec ([self
              (case-lambda
                [(p k2 mk2)
                 (if (and owned (eq? (cb-elem-ev (car mk2)) (cb-frame-below frame)))
                     (begin
                       (set! owned #f)
                       (cb-frame-k-set! frame k2)
                       (cb-sframe-state-set! frame (cb-pair-snd p))
                       (k (cb-pair-fst p) (cons frame mk2)))
                     (k (cb-pair-fst p)
                        (cons (cb-make-sframe (cb-frame-handler frame) (cb-frame-marker frame) k2 mk2 (cb-pair-snd p))
                              mk2)))]
                [(p) (self p cb-id cb-pure-mk)])])
      self)))

(define (cb-take-over inner saved frame state k2 mk2)
  (for-each
   (lambda (s)
     (when (cb-saved? s)
       (cb-sframe-state-set! (cb-saved-frame s) (cb-saved-state s))
       (cb-frame-k-set! (cb-saved-frame s) (cb-saved-k s))))
   saved)
  (fold-left (lambda (mk e) (cons e mk))
             (cons (if (cb-sframe? frame)
                       (begin (cb-frame-k-set! frame k2) (cb-sframe-state-set! frame state) frame)
                       (make-cb-frame (cb-elem-ev frame) (cb-frame-marker frame) (cb-frame-handler frame) k2
                                      (cb-frame-below frame)))
                   mk2)
             inner))

(define (cb-resumption k inner frame)
  (letrec ([self (case-lambda
                   [(v k2 mk2) (k v (cb-reinstate inner frame k2 mk2))]
                   [(v) (self v cb-id cb-pure-mk)])])
    self))

;; A frame like frame with outer continuation k, over mk, keeping its evidence if the evidence below is the same.
(define (cb-remake-frame frame k mk)
  (if (eq? (cb-elem-ev (car mk)) (cb-frame-below frame))
      (make-cb-frame (cb-elem-ev frame) (cb-frame-marker frame) (cb-frame-handler frame) k (cb-frame-below frame))
      (cb-make-frame (cb-frame-handler frame) (cb-frame-marker frame) k mk)))

;; Under the evidence the handler was captured under, the usual case, every captured element is
;; reused. Anywhere else the handlers outside differ, so each frame's evidence is rebuilt.
(define (cb-reinstate inner frame k2 mk2)
  (let ([below (cb-elem-ev (car mk2))]
        [h (cb-frame-handler frame)]
        [marker (cb-frame-marker frame)])
    (if (eq? below (cb-frame-below frame))
        (let ([mk (cons (make-cb-frame (cb-elem-ev frame) marker h k2 below) mk2)])
          (if inner (cons inner mk) mk))
        (cb-rebuild (reverse (if inner (cb-frames inner '()) '()))
                    (cons (cb-make-frame h marker k2 mk2) mk2)))))

;; The frames and suspended operations of an element, innermost first, before acc.
(define (cb-frames e acc)
  (if (cb-slice? e)
      (let loop ([cells (cb-slice-start e)])
        (if (eq? cells (cb-slice-stop e))
            acc
            (cb-frames (car cells) (loop (cdr cells)))))
      (cons e acc)))

(define (cb-find-frame marker mk)
  (let ([e (car mk)])
    (if (and (cb-frame? e) (eq? (cb-frame-marker e) marker))
        e
        (cb-find-frame marker (cdr mk)))))

;; elements are outermost first. copies pairs each saved native frame with its new copy. An ordinary
;; frame whose evidence below is unchanged is reused: it is never changed, and its evidence is still right.
(define (cb-rebuild elements mk)
  (let loop ([elements elements] [mk mk] [copies '()])
    (if (null? elements)
        mk
        (let ([e (car elements)] [rest (cdr elements)])
          (cond
            [(cb-saved? e)
             (let* ([f (cb-saved-frame e)]
                    [g (cb-make-sframe (cb-frame-handler f) (cb-frame-marker f) (cb-saved-k e) mk (cb-saved-state e))])
               (loop rest (cons g mk) (cons (cons f g) copies)))]
            [(cb-frame? e)
             (loop rest
                   (cons (if (eq? (cb-elem-ev (car mk)) (cb-frame-below e))
                             e
                             (cb-make-frame (cb-frame-handler e) (cb-frame-marker e) (cb-frame-k e) mk))
                         mk)
                   copies)]
            [(cb-sunder? e)
             (let* ([c (assq (cb-sunder-frame e) copies)]
                    [g (if c (cdr c) (cb-find-frame (cb-under-owner e) mk))])
               (loop rest (cons (make-cb-sunder (cb-frame-below g) (cb-under-k e) (cb-under-owner e) g) mk) copies))]
            [else
             (loop rest
                   (cons (make-cb-under (cb-frame-below (cb-find-frame (cb-under-owner e) mk))
                                        (cb-under-k e) (cb-under-owner e))
                         mk)
                   copies)])))))

(define cb-abort #f)

;; op-names gives the operation at each evidence index. The top-level evidence performs the operations
;; of Interpreter.Runtime.opHandlers; any other operation ends the program as Impure.
(define (cb-top-evidence op-names)
  (let* ([n (vector-length op-names)]
         [top (make-vector n)]
         [pure (make-vector n)])
    (do ([i 0 (+ i 1)]) ((= i n))
      (let* ([name (vector-ref op-names i)]
             [t (assq (string->symbol name) cb-top-level-ops)])
        (vector-set! top i (if t
                               (let ([f (cdr t)]) (lambda (v k mk) (k (f v) mk)))
                               (lambda (v k mk) (cb-abort (make-cb-impure name v)))))
        (vector-set! pure i (lambda (v k mk) (cb-error "!" name " escaped code typed as pure")))))
    (set! cb-pure-mk (list (make-cb-elem pure)))
    (list (make-cb-elem top))))

;; A run-time error ends the program as an uncaught Haskell error does: output so far, a message on stderr, exit 1.
(define (cb-run op-names body type-text)
  (let ([r (guard (e [#t (flush-output-port (current-output-port))
                         (display-condition e (current-error-port))
                         (newline (current-error-port))
                         (exit 1)])
             (call/1cc
              (lambda (abort)
                (set! cb-abort abort)
                (body (lambda (v mk) (make-cb-pure v)) (cb-top-evidence op-names)))))])
    (display (string-append (cb-show-result r) " : " type-text))
    (newline)
    (flush-output-port (current-output-port))))
