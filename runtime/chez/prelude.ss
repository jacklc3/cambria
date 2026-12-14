;; Cambria runtime prelude for Chez Scheme.
;;
;; cambria-chez prepends this file to every generated program. At M0 it holds
;; the runtime value representation, rendering that matches Haskell's Show for
;; Interpreter.Value.Value and Interpreter.Semantics.Result, and the random
;; source shared with the interpreter in differential mode.
;;
;; Runtime values:
;;   Int        exact integer          Double     flonum
;;   Bool       #t / #f                Str        string
;;   ()         cb-unit                (a, b)     cb-pair
;;   inl / inr  cb-inl / cb-inr        list       cb-list (Scheme list inside)
;;   map        cb-map (association list, insertion order)
;;   weak map   cb-weak (association list from names)
;;   name       cb-name (integer id, as hashUnique numbers them)
;;   closure    Scheme procedure       primitive  cb-prim
;;   continuation cb-cont              handler    cb-handler (with its Show text)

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
(define-record-type cb-cont (fields proc))
(define-record-type cb-handler (fields text clauses))

(define-record-type cb-pure (fields value))
(define-record-type cb-impure (fields op value k))

;; Names are numbered from 1 in order of creation, like Data.Unique.
(define cb-name-counter 0)
(define (cb-fresh-name)
  (set! cb-name-counter (+ cb-name-counter 1))
  (make-cb-name cb-name-counter))

;; Rendering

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
    [(cb-cont? v) "<closure>"]
    [(procedure? v) "<closure>"]
    [else (error 'cb-show "not a Cambria runtime value" v)]))

(define (cb-show-result r)
  (cond
    [(cb-pure? r) (string-append "Pure: " (cb-show (cb-pure-value r)))]
    [(cb-impure? r)
     (string-append "Impure: !" (cb-impure-op r) " " (cb-show (cb-impure-value r)))]
    [else (error 'cb-show-result "not a result" r)]))

;; Doubles follow GHC's show: the shortest digits that read back to the same
;; number, written as 0.1 <= x < 10^7 in fixed notation and otherwise as
;; d.ddde<n>.

(define (cb-string-index s c)
  (let loop ([i 0])
    (cond
      [(= i (string-length s)) #f]
      [(char=? (string-ref s i) c) i]
      [else (loop (+ i 1))])))

;; Returns the digit string ds and exponent e with x = 0.ds * 10^e, for
;; positive finite x. Chez prints the shortest round-tripping digits, with a
;; |precision suffix on subnormals that is dropped here.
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

;; Strings follow GHC's show for String.

(define cb-ascii-names
  '#("NUL" "SOH" "STX" "ETX" "EOT" "ENQ" "ACK" "a" "b" "t" "n" "v" "f" "r" "SO" "SI"
     "DLE" "DC1" "DC2" "DC3" "DC4" "NAK" "SYN" "ETB" "CAN" "EM" "SUB" "ESC"
     "FS" "GS" "RS" "US"))

(define (cb-ascii-digit? c)
  (and (char>=? c #\0) (char<=? c #\9)))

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

;; Random source. With --random-tape FILE on the command line, draws come from
;; the doubles in FILE, one per line, cycling at the end, exactly as
;; `cambria --random-tape FILE` draws them. Otherwise they are pseudo-random.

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
