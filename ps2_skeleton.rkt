#lang plai-typed

(require "ps2-ast.rkt")

;; TODO: Implement the following two functions.
;;
;; parse should take an s-expression representing a program and return an
;; AST corresponding to the program.
;;
;; eval should take an expression e (i.e. an AST) and evaluate e,
;; returning the resulting value.
;;
;; See ps2-ast.rkt and README.md for more information.

(define (parse (s : s-expression)) : Expr
  (cond
    [(s-exp-number? s) (valC (numV (s-exp->number s)))]
    [(s-exp-boolean? s) (valC (boolV (s-exp->boolean s)))]

    [(s-exp-symbol? s) (idC (s-exp->symbol s))]
    [(s-exp-list? s)
     (let* ([l (s-exp->list s)]
            [hd (s-exp->symbol (first l))]
            [tl (rest l)])
       (case hd
         ;; ----- arithmetic -----
         [(+) (plusC (parse (second l)) (parse (third l)))]
         [(*) (timesC (parse (second l)) (parse (third l)))]
         [(equal?) (equal?C (parse(second l)) (parse (third l)))]

         ;; ----- equality & conditionals -----
         [(equal?) (equal?C (parse(second l)) (parse (third l)))]

         ;; TODO: (if g t f) → (ifC (parse (second l)) (parse (third l)) (parse (fourth l)))
         [(if) (ifC (parse (second l)) (parse (third l)) (parse (fourth l)))]

         ;; ----- lists & list ops -----
         [(list) (listC (map parse (rest l)))]  ;; TODO: (list e1 ... en) → (listC (map parse (rest l)))

         [(cons)
          ;; TODO: (cons e1 e2) → (consC (parse (second l)) (parse (third l)))
          (consC (parse (second l)) (parse (third l)))]

         [(first)
          ;; TODO: (first e) → (firstC (parse (second l)))
          (firstC (parse (second l)))]

         [(rest)
          ;; TODO: (rest e) → (restC (parse (second l)))
          (restC (parse (second l)))]

         ;; ----- let / let* -----
         [(let)
          ;; TODO:
          ;; (let ([x1 e1] [x2 e2] ... [xn en]) e) → (letC (list (pair x1 e1) (pair x2 e2) ... (pair xn en)) e)
          ;;   binds-se := (s-exp->list (second l))
          ;;   pairs    := (map (λ (b)
          ;;                       (let* ([p (s-exp->list b)])
          ;;                         (pair (s-exp->symbol (first p))
          ;;                               (parse (second p)))))
          ;;                     binds-se)
          ;;   body := (third l)
          ;;   AST  := (letC pairs (parse body))
          (let* ([pairs (map (lambda (pr)
                               (let ([p (s-exp->list pr)])
                                 (pair [s-exp->symbol (first p)] [parse (second p)])))
                             (s-exp->list (second l)))]
                 [expr (third l)])
            (letC pairs (parse expr)) )]

         [(let*)
          ;; TODO:
          ;; (let* ([x1 e1] [x2 e2] ... [xn en]) e) → (let*C (list (pair x1 e1) (pair x2 e2) ... (pair xn en)) e)
          ;; same binding parsing as let, but AST is (let*C pairs (parse body))
          (let* ([pairs (map (lambda (pr)
                               (let ([p (s-exp->list pr)])
                                 (pair [s-exp->symbol (first p)] [parse (second p)])))
                             (s-exp->list (second l)))]
                 [expr (third l)])
            (let*C pairs (parse expr)) )]

         ;; ----- natrec -----
         [(natrec)
          ;; TODO:
          ;; (natrec e1 e2 (x y e3))
          ;;   e0     := (second l)
          ;;   e-base := (third l)
          ;;   nrec := (s-exp->list (fourth l))
          ;;   x := (s-exp->symbol (first triple))
          ;;   y := (s-exp->symbol (second triple))
          ;;   step := (parse (third triple))
          ;;   AST := (natrecC (parse e0) (parse e-base) x y step)
          (let* ([nrec (s-exp->list (fourth l))])
            (natrecC (parse (second l))
                     (parse (third l))
                     (s-exp->symbol (first nrec))
                     (s-exp->symbol (second nrec))
                     (parse (third nrec))) )]

         ;; ----- listrec -----
         [(listrec)
          ;; TODO:
          ;; (listrec e1 e2 (hd rest res e3))
          ;;   e-list := (second l)
          ;;   e-base := (third l)
          ;;   lrec   := (s-exp->list (fourth l))
          ;;   hdv  := (s-exp->symbol (first  quad))
          ;;   tlv  := (s-exp->symbol (second quad))
          ;;   res  := (s-exp->symbol (third  quad))
          ;;   body := (parse (fourth quad))
          ;;   AST  := (listrecC (parse e-list) (parse e-base) hdv tlv res body)
          (let* ([lrec (s-exp->list (fourth l))])
                 (listrecC (parse (second l))
                           (parse (third l))
                           (s-exp->symbol (first lrec))
                           (s-exp->symbol (second lrec))
                           (s-exp->symbol (third lrec))
                           (parse (fourth lrec))) )]

         ;; ----- unpack -----
         [(unpack)
          ;; TODO:
          ;; (unpack (x1 x2 ... xn) e1 e2)
          ;;   vars := (map s-exp->symbol (s-exp->list (second l)))
          ;;   e1   := (third l)
          ;;   e2   := (fourth l)
          ;;   AST  := (unpackC vars (parse e1) (parse e2))
          (let* ([vars (map s-exp->symbol (s-exp->list (second l)))])
            (unpackC vars (parse (third l)) (parse (fourth l))) )]

         )
       )]
    [else (error 'parse "Not yet implemented.")]
    )
  )

(define-type Binding
  [bind (name : symbol) (val : Value)])

(define-type-alias Env (listof Binding))
(define extend-env cons)
(define empty-env empty)

(define (lookup (x : symbol) (env : Env)) : Value
  (cond
    [(empty? env) (error 'eval "unbound id")]
    [else (if (equal? (bind-name (first env)) x)
              (bind-val (first env))
              (lookup x (rest env)))]) )

;; Helper functions
(define (to-num (v : Value)) : number
  (type-case Value v
    [numV (n) n]
    [else (error 'eval "expected number")]))

(define (to-bool (v : Value)) : boolean
  (type-case Value v
    [boolV (b) b]
    [else (error 'eval "expected boolean")]))

(define (to-list (v : Value)) : (listof Value)
  (type-case Value v
    [listV (vs) vs]
    [else (error 'eval "expected list")]))

(define (value-equal? (v1 : Value) (v2 : Value)) : boolean
  (type-case Value v1
    [numV (n1)
      (type-case Value v2
        [numV (n2) (= n1 n2)]
        [else #f])]
    [boolV (b1)
      (type-case Value v2
        [boolV (b2) (equal? b1 b2)]
        [else #f])]
    [listV (xs)
      (type-case Value v2
        [listV (ys) (value-equal-list? xs ys)]
        [else #f])]))

(define (value-equal-list? (xs : (listof Value)) (ys : (listof Value))) : boolean
  (cond
    [(and (empty? xs) (empty? ys)) #t]
    [(or (empty? xs) (empty? ys)) #f]
    [else (and (value-equal? (first xs) (first ys))
               (value-equal-list? (rest xs) (rest ys)))]))

;; =========================
;; Evaluator with Env
;; =========================

(define (eval/env (e : Expr) (env : Env)) : Value
  (type-case Expr e

    ;; literals & identifiers
    [valC (v) v]
    [idC (x) (lookup x env)]

    ;; arithmetic
    [plusC  (e1 e2)
      (numV (+ (to-num (eval/env e1 env)) (to-num (eval/env e2 env))))]

    [timesC (e1 e2)
      (numV (* (to-num (eval/env e1 env)) (to-num (eval/env e2 env))))]

    ;; equality & conditionals
    [equal?C (e1 e2)
      (boolV (value-equal? (eval/env e1 env) (eval/env e2 env)))]

    [ifC (g t f)
      (if (to-bool (eval/env g env))
          (eval/env t env)
          (eval/env f env))]

    ;; lists
    [listC (es)
      (listV (map (lambda (e1) (eval/env e1 env)) es))]

    [consC (e1 e2)
      (listV (cons (eval/env e1 env)
                   (to-list (eval/env e2 env))))]

    [firstC (e1)
      (let ([xs (to-list (eval/env e1 env))])
        (if (empty? xs)
            (error 'eval "first on empty list")
            (first xs)))]

    [restC (e1)
      (let ([xs (to-list (eval/env e1 env))])
        (if (empty? xs)
            (error 'eval "rest on empty list")
            (listV (rest xs))))]

    ;; bindings
    ;; letC: PARALLEL — evaluate all RHS in original env, then append all binds once
    [letC (pairs body)
      (let* ([bs   (map (lambda (pr) (bind (fst pr) (eval/env (snd pr) env))) pairs)]
             [env* (append bs env)])
        (eval/env body env*))]

    ;; let*C: SEQUENTIAL — fold, each binding sees earlier ones
    [let*C (pairs body)
      (let ([env* (foldl (lambda (pr acc)
                           (extend-env(bind (fst pr)
                                         (eval/env (snd pr) acc))
                                   acc))
                         env
                         pairs)])
        (eval/env body env*))]

    ;; primitive recursion on naturals
    [natrecC (e0 e-base x y e-step)
      (let ([n (to-num (eval/env e0 env))])
        (if (= n 0)
            (eval/env e-base env)
            (let* ([recV (eval/env (natrecC (valC (numV (sub1 n)))
                                            e-base x y e-step)
                                   env)]
                   [env* (extend-env(bind x (numV (sub1 n)))
                                 (extend-env(bind y recV) env))])
              (eval/env e-step env*))))]

    ;; structural recursion on lists
    [listrecC (e-list e-base hd tl res body)
      (let ([xs (to-list (eval/env e-list env))])
        (if (empty? xs)
            (eval/env e-base env)
            (let* ([h    (first xs)]
                   [t    (rest xs)]
                   [recV (eval/env (listrecC (valC (listV t))
                                             e-base hd tl res body)
                                   env)]
                   [env* (append (list (bind hd h)
                                       (bind tl (listV t))
                                       (bind res recV))
                                 env)])
              (eval/env body env*))))]

    ;; unpack multiple variables from a list
    [unpackC (xs e1 e2)
             (let* ([vs (to-list (eval/env e1 env))]
                    [bs (map2 (lambda (x v) (bind x v)) xs vs)]
                    [env* (append bs env)])
               (eval/env e2 env*))]
    
  ) )

(define (eval (e : Expr)) : Value
  (eval/env e empty-env) )
