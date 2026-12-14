;; Ints, doubles, booleans and strings are native Scheme values; closures are procedures (x k mk).
(define-record-type cb-unit-rec)
(define cb-unit (make-cb-unit-rec))
(define-record-type cb-pair (fields fst snd))
(define-record-type cb-inl (fields value))
(define-record-type cb-inr (fields value))
(define-record-type cb-list (fields items))
(define-record-type cb-map (fields entries))
(define-record-type cb-weak (fields entries))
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
      (cb-join ", " (map (lambda (e) (string-append (cb-show (car e)) ": " (cb-show (cdr e))))
                         (cb-map-entries v)))
      "}")]
    [(cb-weak? v)
     (string-append "<weak:" (number->string (length (cb-weak-entries v))) ">")]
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
  (and (cb-equal? (car a) (car b)) (cb-equal? (cdr a) (cdr b))))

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
     (and (cb-map? b) (cb-equal-lists? cb-equal-entries? (cb-map-entries a) (cb-map-entries b)))]
    [(cb-list? a)
     (and (cb-list? b) (cb-equal-lists? cb-equal? (cb-list-items a) (cb-list-items b)))]
    [else #f]))

(define (cb-binary f)
  (make-cb-prim (lambda (p) (f (cb-pair-fst p) (cb-pair-snd p)))))

(define (cb-unary f)
  (make-cb-prim f))

(define (cb-without-key k entries)
  (remp (lambda (e) (cb-equal? (car e) k)) entries))

(define (cb-without-name a entries)
  (remp (lambda (e) (= (cb-name-id (car e)) (cb-name-id a))) entries))

(define (cb-find-name a entries)
  (find (lambda (e) (= (cb-name-id (car e)) (cb-name-id a))) entries))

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
   (cons "insert"
         (cb-binary
          (lambda (kv m)
            (let ([k (cb-pair-fst kv)])
              (make-cb-map (cons (cons k (cb-pair-snd kv)) (cb-without-key k (cb-map-entries m))))))))
   (cons "remove"
         (cb-binary (lambda (k m) (make-cb-map (cb-without-key k (cb-map-entries m))))))
   (cons "lookup"
         (cb-binary
          (lambda (k m)
            (let ([e (find (lambda (e) (cb-equal? (car e) k)) (cb-map-entries m))])
              (if e (cdr e) (cb-error "Key not found in map: " (cb-show k)))))))
   (cons "member"
         (cb-binary (lambda (k m) (and (find (lambda (e) (cb-equal? (car e) k)) (cb-map-entries m)) #t))))
   (cons "winsert"
         (cb-binary
          (lambda (av w)
            (let ([a (cb-pair-fst av)])
              (make-cb-weak (cons (cons a (cb-pair-snd av)) (cb-without-name a (cb-weak-entries w))))))))
   (cons "wremove"
         (cb-binary (lambda (a w) (make-cb-weak (cb-without-name a (cb-weak-entries w))))))
   (cons "wlookup"
         (cb-binary
          (lambda (a w)
            (let ([e (cb-find-name a (cb-weak-entries w))])
              (if e (cdr e) (cb-error "Entry not found in weak map: " (cb-show a)))))))
   (cons "wmember"
         (cb-binary (lambda (a w) (and (cb-find-name a (cb-weak-entries w)) #t))))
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
   (cons "empty" (make-cb-map '()))
   (cons "wempty" (make-cb-weak '()))))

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
