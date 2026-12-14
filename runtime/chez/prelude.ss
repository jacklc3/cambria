;; Ints, doubles, booleans and strings are native Scheme values; closures are procedures (x k mk).
(define-record-type cb-unit-rec)
(define cb-unit (make-cb-unit-rec))
(define-record-type cb-pair (fields fst snd))
(define-record-type cb-inl (fields value))
(define-record-type cb-inr (fields value))
(define-record-type cb-list (fields items))
(define-record-type cb-map (fields root count ghosts))
(define-record-type cb-weak (fields root count))
(define-record-type cb-name (fields id))
(define-record-type cb-prim (fields proc))
;; A captured continuation: the pure continuation, the frames inside the handler (outermost first), and the handler.
(define-record-type cb-cont (fields k frames handler))
;; text is the handler's Show output, which the interpreter prints; ops is an alist from operation symbol to clause.
(define-record-type cb-handler (fields text ret ops fin))
(define-record-type cb-frame (fields handler k))

(define-record-type cb-pure (fields value))
(define-record-type cb-impure (fields op value k))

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
    [(cb-prim? v) "<primitive>"]
    [(cb-handler? v) (cb-handler-text v)]
    [(cb-cont? v) "<closure>"]  ; the interpreter shows VCont as <closure>
    [(procedure? v) "<closure>"]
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

(define (cb-binary f)
  (make-cb-prim (lambda (p) (f (cb-pair-fst p) (cb-pair-snd p)))))

(define (cb-unary f)
  (make-cb-prim f))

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

;; Keyed by the names of Primitives.primitives; aliases are resolved by the compiler.
(define cb-primitives
  (list
   (cons "+" (cb-binary +))
   (cons "-" (cb-binary -))
   (cons "*" (cb-binary *))
   (cons "max" (cb-binary max))
   (cons "/" (cb-binary (lambda (x y) (/ (inexact x) (inexact y)))))
   (cons "++" (cb-binary string-append))
   (cons "<" (cb-binary <))
   (cons ">" (cb-binary >))
   (cons "<=" (cb-binary <=))
   (cons ">=" (cb-binary >=))
   (cons "&&" (cb-binary (lambda (x y) (and x y))))
   (cons "||" (cb-binary (lambda (x y) (or x y))))
   (cons "==" (cb-binary cb-equal?))
   (cons "/=" (cb-binary (lambda (x y) (not (cb-equal? x y)))))
   (cons "hash" (cb-unary (lambda (a) (number->string (cb-name-id a)))))
   (cons "fst" (cb-unary cb-pair-fst))
   (cons "snd" (cb-unary cb-pair-snd))
   (cons "insert" (cb-binary (lambda (kv m) (cb-map-insert (cb-pair-fst kv) (cb-pair-snd kv) m))))
   (cons "remove" (cb-binary cb-map-remove))
   (cons "lookup"
         (cb-binary
          (lambda (k m)
            (let ([e (cb-map-find k m)])
              (if e (cb-entry-value e) (cb-error "Key not found in map: " (cb-show k)))))))
   (cons "member" (cb-binary (lambda (k m) (and (cb-map-find k m) #t))))
   (cons "winsert" (cb-binary (lambda (av w) (cb-weak-insert (cb-pair-fst av) (cb-pair-snd av) w))))
   (cons "wremove" (cb-binary cb-weak-remove))
   (cons "wlookup"
         (cb-binary
          (lambda (a w)
            (let ([e (cb-weak-find a w)])
              (if e (cb-entry-value e) (cb-error "Entry not found in weak map: " (cb-show a)))))))
   (cons "wmember" (cb-binary (lambda (a w) (and (cb-weak-find a w) #t))))
   (cons "::" (cb-binary (lambda (x xs) (make-cb-list (cons x (cb-list-items xs))))))
   (cons "null" (cb-unary (lambda (xs) (null? (cb-list-items xs)))))
   (cons "_uncons"
         (cb-unary
          (lambda (xs)
            (let ([items (cb-list-items xs)])
              (if (null? items)
                  (make-cb-inl cb-unit)
                  (make-cb-inr (make-cb-pair (car items) (make-cb-list (cdr items)))))))))
   (cons "absurd" (cb-unary (lambda (_) (cb-error "absurd: applied to a value of type Void"))))
   (cons "_matchfail" (cb-unary (lambda (_) (cb-error "Pattern match failure: no case matched"))))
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

;; Runs the return clause of the innermost handler, in the pure continuation outside it.
(define (cb-return v mk)
  (let ([fr (car mk)])
    ((cb-handler-ret (cb-frame-handler fr)) v (cb-frame-k fr) (cdr mk))))

;; finally runs outside its handler, so a continuation captured by the handler's clauses never includes it.
(define (cb-install h k mk)
  (let ([fin (cb-handler-fin h)])
    (cons (make-cb-frame h (if fin (lambda (x mk) (fin x k mk)) k)) mk)))

;; Reinstates the captured frames on top of the current ones, the handler's frame taking the current pure continuation.
(define (cb-resume c v k mk)
  (let loop ([frames (cb-cont-frames c)] [mk (cons (make-cb-frame (cb-cont-handler c) k) mk)])
    (if (null? frames)
        ((cb-cont-k c) v mk)
        (loop (cdr frames) (cons (car frames) mk)))))

(define (cb-apply f v k mk)
  (cond
    [(procedure? f) (f v k mk)]
    [(cb-prim? f) (k ((cb-prim-proc f) v) mk)]
    [(cb-cont? f) (cb-resume f v k mk)]
    [else (cb-error "Non-function in application: " (cb-show f))]))

;; The interpreter's dispatch: the nearest handler with a clause for op, then the top-level table, else Impure.
(define (cb-perform op v k mk)
  (let loop ([fs mk] [inner '()])
    (if (null? fs)
        (let ([top (assq op cb-top-level-ops)])
          (if top
              (k ((cdr top) v) mk)
              (make-cb-impure (symbol->string op) v k)))
        (let* ([h (cb-frame-handler (car fs))]
               [clause (assq op (cb-handler-ops h))])
          (if clause
              ((cdr clause) v (make-cb-cont k inner h) (cb-frame-k (car fs)) (cdr fs))
              (loop (cdr fs) (cons (car fs) inner)))))))

;; A run-time error ends the program as an uncaught Haskell error does: output so far, a message on stderr, exit 1.
(define (cb-run body type-text)
  (let ([r (guard (e [#t (flush-output-port (current-output-port))
                         (display-condition e (current-error-port))
                         (newline (current-error-port))
                         (exit 1)])
             (body (lambda (v mk) (make-cb-pure v)) '()))])
    (display (string-append (cb-show-result r) " : " type-text))
    (newline)
    (flush-output-port (current-output-port))))
