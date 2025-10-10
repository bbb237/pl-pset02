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
          ;;   triple := (s-exp->list (fourth l))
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
          ;;   quad   := (s-exp->list (fourth l))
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
       )]  ; fill in cases below
    [else (error 'parse "Not yet implemented.")]
    )
  )

(define (eval (e : Expr)) : Value
  (error 'eval "Not yet implemented.")
  )


(define test '(listrec (list 1 2 3 4 5) 0 (hd tl res (+ hd res)))

  )

(define res (listrecC
  (listC (list (valC (numV 1)) (valC (numV 2)) (valC (numV 3)) (valC (numV 4)) (valC (numV 5))))
  (valC (numV 0))
  'hd
  'tl
  'res
  (plusC (idC 'hd) (idC 'res)))

  )

(define (testp)
  (equal? (parse test)
          res
          )
  )

;(map equal? (map parse test-examples) test-asts)