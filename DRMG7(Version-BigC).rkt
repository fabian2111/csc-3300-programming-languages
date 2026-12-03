#lang typed/racket
(require typed/rackunit)

;Full project implemented

;---------------------------- Type Definitions ----------------------------
(define-type ExprC (U NumC IdC StrC If LamC AppC RocalC BeginC MakeArrayC ArefC AsetC))
(define-type Value (U NumV BoolV StrV CloV PrimV NullV ArrV))
(define-type Ty (U NumT BoolT StrT NullT ArrT FunT))
(define-type Env (Listof Bind))
(define-type TEnv (Listof TBind))

;---------------------------- Struct Definitions ----------------------------
;expressions
(struct NumC ([num : Real]) #:transparent)
(struct IdC ([sym : Symbol]) #:transparent)
(struct StrC ([str : String]) #:transparent)
(struct If ([test : ExprC] [then : ExprC] [alt : ExprC]) #:transparent)
(struct LamC ([params : (Listof Symbol)] [types : (Listof Ty)] [body : ExprC]) #:transparent)
(struct AppC ([fun : ExprC] [args : (Listof ExprC)]) #:transparent)
(struct RocalC ([name : Symbol] [type : Ty] [rhs : ExprC] [body : ExprC]) #:transparent)
(struct BeginC ([first : ExprC] [rest : (Listof ExprC)]) #:transparent)
(struct MakeArrayC ([len : ExprC] [init : ExprC]) #:transparent)
(struct ArefC ([arr : ExprC] [idx : ExprC]) #:transparent)
(struct AsetC ([arr : ExprC] [idx : ExprC] [val : ExprC]) #:transparent)

;values
(struct NumV ([num : Real]) #:transparent)
(struct BoolV ([boo : Boolean]) #:transparent)
(struct StrV ([str : String]) #:transparent)
(struct CloV ([args : (Listof Symbol)] [body : ExprC] [env : Env]) #:transparent)
(struct PrimV ([op : Symbol]) #:transparent)
(struct NullV () #:transparent)
(struct ArrV ([loc : Location] [len : Natural]) #:transparent)

;types
(struct NumT () #:transparent)
(struct BoolT () #:transparent)
(struct StrT () #:transparent)
(struct NullT () #:transparent)
(struct ArrT ([elem : Ty]) #:transparent)
(struct FunT ([args : (Listof Ty)] [ret : Ty]) #:transparent)

;store
(define-type Location Natural)
(define-type StoreValue (U Location Value))
(define-type Store (Vectorof StoreValue))
(struct InitialBinding ([name : Symbol] [val : Value]) #:transparent)
(struct Bind ([name : Symbol] [location : Location]) #:transparent)

;type environment
(struct TBind ([name : Symbol] [type : Ty]) #:transparent)

;environment mapping names to store locations (same order as initial-env)
(define top-env
  (list
   (Bind 'true 1) (Bind 'false 2)
   (Bind '+ 3) (Bind '- 4)
   (Bind '* 5) (Bind '/ 6)
   (Bind '<= 7) (Bind 'num-eq? 8)
   (Bind 'str-eq? 9) (Bind 'substring 10)
   (Bind 'strlen 11)))

;the values that fill the first locations of the store (same order as top-env)
(define initial-env
  (list
   (InitialBinding 'true (BoolV #t)) (InitialBinding 'false (BoolV #f))
   (InitialBinding '+ (PrimV '+)) (InitialBinding '- (PrimV '-))
   (InitialBinding '* (PrimV '*)) (InitialBinding '/ (PrimV '/))
   (InitialBinding '<= (PrimV '<=)) (InitialBinding 'num-eq? (PrimV 'num-eq?))
   (InitialBinding 'str-eq? (PrimV 'str-eq?)) (InitialBinding 'substring (PrimV 'substring))
   (InitialBinding 'strlen (PrimV 'strlen))))

;the base type environment
(define base-tenv : TEnv
  (list
   (TBind 'true (BoolT)) (TBind 'false (BoolT))
   (TBind '+ (FunT (list (NumT) (NumT)) (NumT)))
   (TBind '- (FunT (list (NumT) (NumT)) (NumT)))
   (TBind '* (FunT (list (NumT) (NumT)) (NumT)))
   (TBind '/ (FunT (list (NumT) (NumT)) (NumT)))
   (TBind '<= (FunT (list (NumT) (NumT)) (BoolT)))
   (TBind 'num-eq? (FunT (list (NumT) (NumT)) (BoolT)))
   (TBind 'str-eq? (FunT (list (StrT) (StrT)) (BoolT)))
   (TBind 'substring (FunT (list (StrT) (NumT) (NumT)) (StrT)))
   (TBind 'strlen (FunT (list (StrT)) (NumT)))))

;reserved keywords
(define reserved '(if = local rocal % : -> in begin))

;---------------------------- Store Functions ----------------------------

;takes in a memory size and returns a populated store
(define (make-initial-store [memsize : Natural]) : Store
  (cond
    [(< memsize 1) (error 'make-initial-store "DRMG: Store length should be minimum 1")]
    [else
     (define store : Store (make-vector memsize 0))
     (populate-store store initial-env)
     store]))

;puts the initial bindings' values into consecutive locations of the store
(define (populate-store [sto : Store] [bindings : (Listof InitialBinding)]) : Void
  (cond
    [(empty? bindings) (void)]
    [else
     (define location (allocate sto 1))
     (vector-set! sto location (InitialBinding-val (first bindings)))
     (populate-store sto (rest bindings))]))

;reserves size cells in the store and returns the first location of them
(define (allocate [sto : Store] [size : Natural]) : Location
  (define start (assert (vector-ref sto 0) exact-nonnegative-integer?))
  (define next (+ start size))
  (cond
    [(>= next (vector-length sto)) (error 'allocate "DRMG: Out of Memory when trying to allocate")]
    [else (vector-set! sto 0 next) (+ start 1)]))

;reads the value stored at a location (errors if the cell does not hold a value)
(define (fetch [sto : Store] [loc : Location]) : Value
  (define v (vector-ref sto loc))
  (cond
    [(NumV? v) v]
    [(BoolV? v) v]
    [(StrV? v) v]
    [(CloV? v) v]
    [(PrimV? v) v]
    [(NullV? v) v]
    [(ArrV? v) v]
    [else (error 'fetch "DRMG: store location ~v does not hold a value" loc)]))

;---- store tests
(check-exn #rx"DRMG" (lambda () (make-initial-store 0)))
(check-exn #rx"DRMG" (lambda () (allocate (make-initial-store 12) 5)))
(check-equal? (fetch (make-initial-store 50) 3) (PrimV '+))
(check-equal? (fetch (make-initial-store 50) 1) (BoolV #t))
(check-exn #rx"DRMG" (lambda () (fetch (make-initial-store 50) 0)))

;---------------------------- Serialize ----------------------------

;takes in a value and returns a serialized string
(define (serialize [val : Value]) : String
  (match val
    [(BoolV b) (if b "true" "false")]
    [(NumV n) (~v n)]
    [(StrV s) (~v s)]
    [(CloV _ _ _) "#<procedure>"]
    [(PrimV _) "#<primop>"]
    [(NullV) "null"]
    [(ArrV _ _) "#<array>"]))

(check-equal? (serialize (NumV 5)) "5")
(check-equal? (serialize (NumV 2.5)) "2.5")
(check-equal? (serialize (BoolV #t)) "true")
(check-equal? (serialize (BoolV #f)) "false")
(check-equal? (serialize (StrV "hello")) "\"hello\"")
(check-equal? (serialize (CloV '() (NumC 5) '())) "#<procedure>")
(check-equal? (serialize (PrimV '+)) "#<primop>")
(check-equal? (serialize (NullV)) "null")
(check-equal? (serialize (ArrV 10 1)) "#<array>")

;---------------------------- Lookups ----------------------------

;finds the store location bound to a symbol in the environment
(define (lookup [sym : Symbol] [env : Env]) : Location
  (cond
    [(empty? env) (error 'lookup "DRMG: Binding was not found for ~v" sym)]
    [(symbol=? sym (Bind-name (first env))) (Bind-location (first env))]
    [else (lookup sym (rest env))]))

;finds the type bound to a symbol in the type environment
(define (lookup-type [sym : Symbol] [env : TEnv]) : Ty
  (cond
    [(empty? env) (error 'type-check "DRMG: Unbound identifier ~v" sym)]
    [(symbol=? sym (TBind-name (first env))) (TBind-type (first env))]
    [else (lookup-type sym (rest env))]))

;adds each name with its type to the front of the type environment
(define (extend-tenv [names : (Listof Symbol)] [tys : (Listof Ty)] [env : TEnv]) : TEnv
  (match* (names tys)
    [('() '()) env]
    [((cons n n-rest) (cons t t-rest)) (extend-tenv n-rest t-rest (cons (TBind n t) env))]
    [(_ _) (error 'extend-tenv "DRMG: name/type count mismatch")]))

(check-equal? (lookup 'b (list (Bind 'a 5) (Bind 'b 12))) 12)
(check-equal? (lookup 'x (list (Bind 'x 7) (Bind 'x 9))) 7)
(check-equal? (lookup '+ top-env) 3)
(check-equal? (lookup 'strlen top-env) 11)
(check-exn #rx"DRMG: Binding was not found" (lambda () (lookup 'c '())))

(check-equal? (lookup-type 'true base-tenv) (BoolT))
(check-equal? (lookup-type 'x (list (TBind 'x (NumT)) (TBind 'x (StrT)))) (NumT))
(check-exn #rx"DRMG" (lambda () (lookup-type 'nope base-tenv)))
(check-equal? (extend-tenv '(a b) (list (NumT) (StrT)) '())
              (list (TBind 'b (StrT)) (TBind 'a (NumT))))
(check-exn #rx"DRMG" (lambda () (extend-tenv '(a) '() '())))

;---------------------------- Parser Helpers ----------------------------

;returns #t if a list of symbols contains a repeated symbol
(define (has-duplicates? [symbols : (Listof Symbol)]) : Boolean
  (cond
    [(empty? symbols) #f]
    [(member (first symbols) (rest symbols)) #t]
    [else (has-duplicates? (rest symbols))]))

;returns #t if s is a symbol that is not a reserved keyword
(define (valid-id? [s : Sexp]) : Boolean
  (and (symbol? s) (not (member s reserved)) #t))

;returns #t if every symbol in the list is a valid identifier
(define (all-valid-ids? [syms : (Listof Symbol)]) : Boolean
  (cond
    [(empty? syms) #t]
    [(valid-id? (first syms)) (all-valid-ids? (rest syms))]
    [else #f]))

(check-equal? (has-duplicates? '(x y z)) #f)
(check-equal? (has-duplicates? '(x y x)) #t)
(check-equal? (has-duplicates? '()) #f)
(check-equal? (valid-id? 'x) #t)
(check-equal? (valid-id? 'if) #f)
(check-equal? (valid-id? ':) #f)
(check-equal? (valid-id? 4) #f)
(check-equal? (all-valid-ids? '(a b c)) #t)
(check-equal? (all-valid-ids? '(a begin c)) #f)

;---------------------------- Type Parser ----------------------------

;parses an s-expression into a type
(define (parse-type [s : Sexp]) : Ty
  (match s
    ['Real (NumT)]
    ['Bool (BoolT)]
    ['Str (StrT)]
    ['Null (NullT)]
    [(list 'Arr elem) (ArrT (parse-type elem))]
    [(list arg-tys ... '-> ret) (FunT (parse-types (cast arg-tys (Listof Sexp))) (parse-type ret))]
    [_ (error 'parse-type "DRMG: Invalid type ~e" s)]))

;parses a list of s-expressions into a list of types
(define (parse-types [ss : (Listof Sexp)]) : (Listof Ty)
  (match ss
    ['() '()]
    [(cons f r) (cons (parse-type f) (parse-types r))]))

(check-equal? (parse-type 'Real) (NumT))
(check-equal? (parse-type 'Bool) (BoolT))
(check-equal? (parse-type 'Str) (StrT))
(check-equal? (parse-type 'Null) (NullT))
(check-equal? (parse-type '{Arr Real}) (ArrT (NumT)))
(check-equal? (parse-type '{Arr {Arr Str}}) (ArrT (ArrT (StrT))))
(check-equal? (parse-type '{Real -> Real}) (FunT (list (NumT)) (NumT)))
(check-equal? (parse-type '{Real Str -> Bool}) (FunT (list (NumT) (StrT)) (BoolT)))
(check-equal? (parse-type '{-> Real}) (FunT '() (NumT)))
(check-equal? (parse-type '{{Real -> Real} {Arr Bool} -> Null})
              (FunT (list (FunT (list (NumT)) (NumT)) (ArrT (BoolT))) (NullT)))
(check-exn #rx"DRMG" (lambda () (parse-type 'Foo)))
(check-exn #rx"DRMG" (lambda () (parse-type '{Arr})))
(check-exn #rx"DRMG" (lambda () (parse-type '{Real Real})))
(check-exn #rx"DRMG" (lambda () (parse-type 5)))

;---------------------------- Parser ----------------------------

;parses an s-expression into an ExprC
(define (parse [s : Sexp]) : ExprC
  (match s
    [(? real? n) (NumC n)]
    [(? string? str) (StrC str)]
    [(? symbol? sym)
     (cond
       [(valid-id? sym) (IdC sym)]
       [else (error 'parse "DRMG: Incorrect usage of DRMG syntax: ~e" sym)])]
    [(list 'if test then alt) (If (parse test) (parse then) (parse alt))]
    [(list 'if _ ...) (error 'parse "DRMG: Invalid syntax for if: ~e" s)]
    [(list '% (list (? symbol? names) ': tys) ... '-> body)
     (define ns (cast names (Listof Symbol)))
     (cond
       [(not (all-valid-ids? ns))
        (error 'parse "DRMG: Reserved DRMG word used as parameter in ~e" s)]
       [(has-duplicates? ns)
        (error 'parse "DRMG: Duplicate function parameters in ~e" s)]
       [else (LamC ns (parse-types (cast tys (Listof Sexp))) (parse body))])]
    [(list 'local (list (? symbol? names) ': tys '= rhss) ... 'in body)
     (define ns (cast names (Listof Symbol)))
     (cond
       [(not (all-valid-ids? ns))
        (error 'parse "DRMG: Reserved word used as local variable in ~e" s)]
       [(has-duplicates? ns)
        (error 'parse "DRMG: Duplicate variables in local ~e" s)]
       [else (AppC (LamC ns (parse-types (cast tys (Listof Sexp))) (parse body))
                   (parse-list (cast rhss (Listof Sexp))))])]
    [(list 'rocal (list (? symbol? name) ': ty '= rhs) 'in body)
     (cond
       [(valid-id? name) (RocalC name (parse-type ty) (parse rhs) (parse body))]
       [else (error 'parse "DRMG: Reserved word used as rocal variable in ~e" s)])]
    [(list 'begin e es ...) (BeginC (parse e) (parse-list (cast es (Listof Sexp))))]
    [(list 'make-array len init) (MakeArrayC (parse len) (parse init))]
    [(list 'aref arr idx) (ArefC (parse arr) (parse idx))]
    [(list 'aset! arr idx val) (AsetC (parse arr) (parse idx) (parse val))]
    [(list fun args ...) (AppC (parse fun) (parse-list (cast args (Listof Sexp))))]
    [_ (error 'parse "DRMG: Invalid syntax: ~e" s)]))

;parses a list of s-expressions into a list of ExprC
(define (parse-list [ss : (Listof Sexp)]) : (Listof ExprC)
  (match ss
    ['() '()]
    [(cons f r) (cons (parse f) (parse-list r))]))

;basic forms
(check-equal? (parse 4) (NumC 4))
(check-equal? (parse "test") (StrC "test"))
(check-equal? (parse 'Hello) (IdC 'Hello))
(check-equal? (parse '{if true 10 20}) (If (IdC 'true) (NumC 10) (NumC 20)))
(check-equal? (parse '{+ 2 3}) (AppC (IdC '+) (list (NumC 2) (NumC 3))))
;lambda
(check-equal? (parse '{% [x : Real] [y : Str] -> x})
              (LamC '(x y) (list (NumT) (StrT)) (IdC 'x)))
(check-equal? (parse '{% -> 3}) (LamC '() '() (NumC 3)))
(check-equal? (parse '{% [f : {Real -> Real}] -> {f 1}})
              (LamC '(f) (list (FunT (list (NumT)) (NumT))) (AppC (IdC 'f) (list (NumC 1)))))
;local desugars into an application of a lambda
(check-equal? (parse '{local [x : Real = 4] [s : Str = "a"] in x})
              (AppC (LamC '(x s) (list (NumT) (StrT)) (IdC 'x)) (list (NumC 4) (StrC "a"))))
;rocal
(check-equal? (parse '{rocal [f : {Real -> Real} = {% [n : Real] -> n}] in f})
              (RocalC 'f (FunT (list (NumT)) (NumT))
                      (LamC '(n) (list (NumT)) (IdC 'n)) (IdC 'f)))
;begin and arrays
(check-equal? (parse '{begin 1 2 3}) (BeginC (NumC 1) (list (NumC 2) (NumC 3))))
(check-equal? (parse '{begin 1}) (BeginC (NumC 1) '()))
(check-equal? (parse '{make-array 3 0}) (MakeArrayC (NumC 3) (NumC 0)))
(check-equal? (parse '{aref a 0}) (ArefC (IdC 'a) (NumC 0)))
(check-equal? (parse '{aset! a 0 5}) (AsetC (IdC 'a) (NumC 0) (NumC 5)))
;errors
(check-exn #rx"DRMG" (lambda () (parse '{})))
(check-exn #rx"DRMG" (lambda () (parse '{if true 4})))
(check-exn #rx"DRMG" (lambda () (parse '{% [x : Real] [x : Real] -> x})))
(check-exn #rx"DRMG" (lambda () (parse '{% [if : Real] -> 3})))
(check-exn #rx"DRMG" (lambda () (parse '{% [x : Foo] -> 3})))
(check-exn #rx"DRMG" (lambda () (parse '{local [z : Real = 1] [z : Real = 9] in z})))
(check-exn #rx"DRMG" (lambda () (parse '{local [local : Str = ""] in "World"})))
(check-exn #rx"DRMG" (lambda () (parse '{rocal [if : Real = 1] in 2})))
(check-exn #rx"DRMG" (lambda () (parse '{+ if 4})))
(check-exn #rx"DRMG" (lambda () (parse '{* % 2})))
(check-exn #rx"DRMG" (lambda () (parse ':)))
(check-exn #rx"DRMG" (lambda () (parse '{begin})))

;---------------------------- Type Checker ----------------------------

;computes the type of an expression in the given type environment, or errors
(define (type-check [e : ExprC] [env : TEnv]) : Ty
  (match e
    [(NumC _) (NumT)]
    [(StrC _) (StrT)]
    [(IdC s) (lookup-type s env)]
    [(If test then alt)
     (define test-ty (type-check test env))
     (define then-ty (type-check then env))
     (define alt-ty (type-check alt env))
     (cond
       [(not (equal? test-ty (BoolT)))
        (error 'type-check "DRMG: if condition must be Bool, got ~v in ~v" test-ty e)]
       [(not (equal? then-ty alt-ty))
        (error 'type-check "DRMG: if branches have different types ~v and ~v in ~v" then-ty alt-ty e)]
       [else then-ty])]
    [(LamC params types body)
     (FunT types (type-check body (extend-tenv params types env)))]
    [(AppC fun args)
     (define fun-ty (type-check fun env))
     (define arg-tys (type-check-list args env))
     (match fun-ty
       [(FunT param-tys ret)
        (cond
          [(equal? param-tys arg-tys) ret]
          [else (error 'type-check "DRMG: function expects arguments ~v but got ~v in ~v"
                       param-tys arg-tys e)])]
       [_ (error 'type-check "DRMG: applied a non-function of type ~v in ~v" fun-ty e)])]
    [(RocalC name ty rhs body)
     (define new-env (cons (TBind name ty) env))
     (define rhs-ty (type-check rhs new-env))
     (cond
       [(equal? rhs-ty ty) (type-check body new-env)]
       [else (error 'type-check "DRMG: rocal declared type ~v but right-hand side has type ~v in ~v"
                    ty rhs-ty e)])]
    [(BeginC first-e rest-es) (type-check-seq first-e rest-es env)]
    [(MakeArrayC len init)
     (define len-ty (type-check len env))
     (define init-ty (type-check init env))
     (cond
       [(equal? len-ty (NumT)) (ArrT init-ty)]
       [else (error 'type-check "DRMG: make-array length must be Real, got ~v in ~v" len-ty e)])]
    [(ArefC arr idx)
     (define arr-ty (type-check arr env))
     (define idx-ty (type-check idx env))
     (match arr-ty
       [(ArrT elem)
        (cond
          [(equal? idx-ty (NumT)) elem]
          [else (error 'type-check "DRMG: aref index must be Real, got ~v in ~v" idx-ty e)])]
       [_ (error 'type-check "DRMG: aref expects an array, got ~v in ~v" arr-ty e)])]
    [(AsetC arr idx val)
     (define arr-ty (type-check arr env))
     (define idx-ty (type-check idx env))
     (define val-ty (type-check val env))
     (match arr-ty
       [(ArrT elem)
        (cond
          [(not (equal? idx-ty (NumT)))
           (error 'type-check "DRMG: aset! index must be Real, got ~v in ~v" idx-ty e)]
          [(not (equal? elem val-ty))
           (error 'type-check "DRMG: aset! stores ~v into an array of ~v in ~v" val-ty elem e)]
          [else (NullT)])]
       [_ (error 'type-check "DRMG: aset! expects an array, got ~v in ~v" arr-ty e)])]))

;type-checks every expression in a list and returns their types in order
(define (type-check-list [es : (Listof ExprC)] [env : TEnv]) : (Listof Ty)
  (match es
    ['() '()]
    [(cons f r) (cons (type-check f env) (type-check-list r env))]))

;type-checks a non-empty sequence of expressions and returns the type of the last
(define (type-check-seq [first-e : ExprC] [rest-es : (Listof ExprC)] [env : TEnv]) : Ty
  (define ty (type-check first-e env))
  (match rest-es
    ['() ty]
    [(cons next more) (type-check-seq next more env)]))

;parses and then type-checks an s-expression in the base type environment
(define (tc [s : Sexp]) : Ty
  (type-check (parse s) base-tenv))

;constants, ids
(check-equal? (tc 5) (NumT))
(check-equal? (tc "hi") (StrT))
(check-equal? (tc 'true) (BoolT))
(check-equal? (tc '+) (FunT (list (NumT) (NumT)) (NumT)))
(check-exn #rx"DRMG" (lambda () (tc 'unbound)))
;if
(check-equal? (tc '{if true 1 2}) (NumT))
(check-equal? (tc '{if {<= 1 2} "a" "b"}) (StrT))
(check-exn #rx"DRMG" (lambda () (tc '{if 1 2 3})))
(check-exn #rx"DRMG" (lambda () (tc '{if true 1 "a"})))
;primitive applications
(check-equal? (tc '{+ 1 2}) (NumT))
(check-equal? (tc '{<= 1 2}) (BoolT))
(check-equal? (tc '{num-eq? 1 2}) (BoolT))
(check-equal? (tc '{str-eq? "a" "b"}) (BoolT))
(check-equal? (tc '{substring "hello" 1 3}) (StrT))
(check-equal? (tc '{strlen "abc"}) (NumT))
(check-exn #rx"DRMG" (lambda () (tc '{+ 1 "a"})))
(check-exn #rx"DRMG" (lambda () (tc '{+ 1})))
(check-exn #rx"DRMG" (lambda () (tc '{+ 1 2 3})))
(check-exn #rx"DRMG" (lambda () (tc '{str-eq? 1 2})))
(check-exn #rx"DRMG" (lambda () (tc '{num-eq? "a" "b"})))
(check-exn #rx"DRMG" (lambda () (tc '{3 4})))
;lambda and local
(check-equal? (tc '{% [x : Real] -> {+ x 1}}) (FunT (list (NumT)) (NumT)))
(check-equal? (tc '{% [x : Real] [s : Str] -> {str-eq? s "a"}})
              (FunT (list (NumT) (StrT)) (BoolT)))
(check-equal? (tc '{{% [x : Real] -> x} 4}) (NumT))
(check-exn #rx"DRMG" (lambda () (tc '{{% [x : Real] -> x} "s"})))
(check-exn #rx"DRMG" (lambda () (tc '{% [x : Real] -> {str-eq? x "a"}})))
(check-equal? (tc '{local [x : Real = 4] [y : Real = 5] in {+ x y}}) (NumT))
(check-exn #rx"DRMG" (lambda () (tc '{local [x : Str = 4] in x})))
(check-exn #rx"DRMG" (lambda () (tc '{local [x : Real = 4] in y})))
;rocal
(check-equal? (tc '{rocal [f : {Real -> Real} = {% [n : Real] -> {if {<= n 0} 0 {f {- n 1}}}}]
                     in {f 3}})
              (NumT))
(check-exn #rx"DRMG" (lambda () (tc '{rocal [f : Real = "a"] in f})))
(check-exn #rx"DRMG" (lambda () (tc '{rocal [f : {Real -> Real} = {% [n : Real] -> "a"}] in f})))
;begin
(check-equal? (tc '{begin 1 "a"}) (StrT))
(check-equal? (tc '{begin 1}) (NumT))
(check-exn #rx"DRMG" (lambda () (tc '{begin {+ 1 "a"} 2})))
;arrays
(check-equal? (tc '{make-array 3 0}) (ArrT (NumT)))
(check-equal? (tc '{make-array 3 "s"}) (ArrT (StrT)))
(check-equal? (tc '{aref {make-array 3 0} 1}) (NumT))
(check-equal? (tc '{aset! {make-array 3 0} 1 5}) (NullT))
(check-exn #rx"DRMG" (lambda () (tc '{make-array "a" 0})))
(check-exn #rx"DRMG" (lambda () (tc '{aref 5 1})))
(check-exn #rx"DRMG" (lambda () (tc '{aref {make-array 3 0} "a"})))
(check-exn #rx"DRMG" (lambda () (tc '{aset! 5 1 2})))
(check-exn #rx"DRMG" (lambda () (tc '{aset! {make-array 3 0} "a" 2})))
(check-exn #rx"DRMG" (lambda () (tc '{aset! {make-array 3 0} 1 "a"})))

;---------------------------- Array / Primitive Helpers ----------------------------

;writes each value into consecutive store cells starting at start
(define (fill-store! [vals : (Listof Value)] [start : Natural] [sto : Store]) : Void
  (match vals
    ['() (void)]
    [(cons val rest-vals)
     (vector-set! sto start val)
     (fill-store! rest-vals (+ start 1) sto)]))

;allocates a new array holding the given values and returns it
(define (new-array [vals : (Listof Value)] [sto : Store]) : ArrV
  (define len (length vals))
  (cond
    [(< len 1) (error 'new-array "DRMG: arrays need at least one cell")]
    [else
     (define base (allocate sto len))
     (fill-store! vals base sto)
     (ArrV base len)]))

;a list containing n copies of v
(define (repeat-value [n : Natural] [v : Value]) : (Listof Value)
  (cond
    [(zero? n) '()]
    [else (cons v (repeat-value (- n 1) v))]))

;returns idx as a Natural if 0 <= idx < len, errors otherwise
(define (check-index [idx : Real] [len : Natural]) : Natural
  (cond
    [(and (exact-nonnegative-integer? idx) (< idx len)) idx]
    [else (error 'array "DRMG: index ~v out of range for array of length ~v" idx len)]))

;the first array in a fresh store lands right after the 11 primitive cells
(check-equal? (new-array (list (NumV 1) (NumV 2)) (make-initial-store 100)) (ArrV 12 2))
(check-equal? (repeat-value 3 (NumV 0)) (list (NumV 0) (NumV 0) (NumV 0)))
(check-equal? (repeat-value 0 (NumV 0)) '())
(check-exn #rx"DRMG" (lambda () (new-array '() (make-initial-store 100))))
(check-equal? (check-index 2 3) 2)
(check-exn #rx"DRMG" (lambda () (check-index 3 3)))
(check-exn #rx"DRMG" (lambda () (check-index -1 3)))
(check-exn #rx"DRMG" (lambda () (check-index 1.5 3)))

;---------------------------- Interp Primitives ----------------------------

;performs the primitive operation named by op on the argument values
(define (interp-prim [op : Symbol] [args : (Listof Value)]) : Value
  (match op
    ['+
     (match args
       [(list (NumV a) (NumV b)) (NumV (+ a b))]
       [_ (error 'interp-prim "DRMG: + expected two numbers, got ~v" args)])]
    ['-
     (match args
       [(list (NumV a) (NumV b)) (NumV (- a b))]
       [_ (error 'interp-prim "DRMG: - expected two numbers, got ~v" args)])]
    ['*
     (match args
       [(list (NumV a) (NumV b)) (NumV (* a b))]
       [_ (error 'interp-prim "DRMG: * expected two numbers, got ~v" args)])]
    ['/
     (match args
       [(list (NumV a) (NumV b))
        (if (zero? b)
            (error 'interp-prim "DRMG: Division by zero")
            (NumV (/ a b)))]
       [_ (error 'interp-prim "DRMG: / expected two numbers, got ~v" args)])]
    ['<=
     (match args
       [(list (NumV a) (NumV b)) (BoolV (<= a b))]
       [_ (error 'interp-prim "DRMG: <= expected two numbers, got ~v" args)])]
    ['num-eq?
     (match args
       [(list (NumV a) (NumV b)) (BoolV (= a b))]
       [_ (error 'interp-prim "DRMG: num-eq? expected two numbers, got ~v" args)])]
    ['str-eq?
     (match args
       [(list (StrV a) (StrV b)) (BoolV (string=? a b))]
       [_ (error 'interp-prim "DRMG: str-eq? expected two strings, got ~v" args)])]
    ['strlen
     (match args
       [(list (StrV s)) (NumV (string-length s))]
       [_ (error 'interp-prim "DRMG: strlen expects one string, got ~v" args)])]
    ['substring
     (match args
       [(list (StrV s) (NumV n1) (NumV n2))
        (cond
          [(not (and (exact-nonnegative-integer? n1)
                     (exact-nonnegative-integer? n2)))
           (error 'interp-prim "DRMG: Invalid substring indices ~v ~v" n1 n2)]
          [(< n2 n1)
           (error 'interp-prim "DRMG: Second input is less than first input")]
          [(> n2 (string-length s))
           (error 'interp-prim "DRMG: Range exceeds string length")]
          [else (StrV (substring s n1 n2))])]
       [_ (error 'interp-prim "DRMG: Invalid substring arguments ~v" args)])]
    [_ (error 'interp-prim "DRMG: Unknown primitive operator ~v" op)]))

(check-equal? (interp-prim '+ (list (NumV 2) (NumV 3))) (NumV 5))
(check-equal? (interp-prim '- (list (NumV 10) (NumV 3))) (NumV 7))
(check-equal? (interp-prim '* (list (NumV 4) (NumV 3))) (NumV 12))
(check-equal? (interp-prim '/ (list (NumV 12) (NumV 3))) (NumV 4))
(check-equal? (interp-prim '/ (list (NumV 5) (NumV 2))) (NumV 5/2))
(check-equal? (interp-prim '<= (list (NumV 3) (NumV 5))) (BoolV #t))
(check-equal? (interp-prim '<= (list (NumV 5) (NumV 3))) (BoolV #f))
(check-equal? (interp-prim '<= (list (NumV 4) (NumV 4))) (BoolV #t))
(check-equal? (interp-prim 'num-eq? (list (NumV 4) (NumV 4))) (BoolV #t))
(check-equal? (interp-prim 'num-eq? (list (NumV 4) (NumV 5))) (BoolV #f))
(check-equal? (interp-prim 'str-eq? (list (StrV "a") (StrV "a"))) (BoolV #t))
(check-equal? (interp-prim 'str-eq? (list (StrV "a") (StrV "b"))) (BoolV #f))
(check-equal? (interp-prim 'strlen (list (StrV "abc"))) (NumV 3))
(check-equal? (interp-prim 'substring (list (StrV "hello") (NumV 1) (NumV 3))) (StrV "el"))
(check-exn #rx"DRMG: Division by zero" (lambda () (interp-prim '/ (list (NumV 5) (NumV 0)))))
(check-exn #rx"DRMG" (lambda () (interp-prim '+ (list (NumV 2) (StrV "hello")))))
(check-exn #rx"DRMG" (lambda () (interp-prim '- (list (NumV 2)))))
(check-exn #rx"DRMG" (lambda () (interp-prim '* (list (NumV 2) (NumV 3) (NumV 4)))))
(check-exn #rx"DRMG" (lambda () (interp-prim '<= (list (StrV "a") (NumV 1)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'num-eq? (list (NumV 1)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'str-eq? (list (NumV 1) (NumV 1)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'strlen (list (NumV 1)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'substring (list (StrV "hi") (NumV 1) (NumV 5)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'substring (list (StrV "hi") (NumV 2) (NumV 1)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'substring (list (StrV "hi") (NumV -1) (NumV 1)))))
(check-exn #rx"DRMG" (lambda () (interp-prim 'substring (list (NumV 1)))))
(check-exn #rx"DRMG: Unknown primitive operator" (lambda () (interp-prim '? (list (NumV 2)))))

;---------------------------- Interp ----------------------------

;evaluates an expression in an environment and store, producing a value
(define (interp [e : ExprC] [env : Env] [sto : Store]) : Value
  (match e
    [(NumC n) (NumV n)]
    [(StrC s) (StrV s)]
    [(IdC s) (fetch sto (lookup s env))]
    [(If test then alt)
     (match (interp test env sto)
       [(BoolV #t) (interp then env sto)]
       [(BoolV #f) (interp alt env sto)]
       [_ (error 'interp "DRMG: condition is not a boolean value in ~v" e)])]
    [(LamC params _ body) (CloV params body env)]
    [(RocalC name _ rhs body)
     (define loc (allocate sto 1))
     (vector-set! sto loc (NullV))
     (define new-env (cons (Bind name loc) env))
     (vector-set! sto loc (interp rhs new-env sto))
     (interp body new-env sto)]
    [(BeginC first-e rest-es) (interp-seq first-e rest-es env sto)]
    [(MakeArrayC len init)
     (define len-val (interp len env sto))
     (define init-val (interp init env sto))
     (match len-val
       [(NumV (? exact-positive-integer? n)) (new-array (repeat-value n init-val) sto)]
       [_ (error 'interp "DRMG: make-array expects a positive integer size, got ~v" len-val)])]
    [(ArefC arr idx)
     (define arr-val (interp arr env sto))
     (define idx-val (interp idx env sto))
     (match* (arr-val idx-val)
       [((ArrV base len) (NumV n)) (fetch sto (+ base (check-index n len)))]
       [(_ _) (error 'interp "DRMG: aref expects an array and an index in ~v" e)])]
    [(AsetC arr idx val)
     (define arr-val (interp arr env sto))
     (define idx-val (interp idx env sto))
     (define new-val (interp val env sto))
     (match* (arr-val idx-val)
       [((ArrV base len) (NumV n))
        (vector-set! sto (+ base (check-index n len)) new-val)
        (NullV)]
       [(_ _) (error 'interp "DRMG: aset! expects an array and an index in ~v" e)])]
    [(AppC fun args)
     (define fun-val (interp fun env sto))
     (define arg-vals (interp-args args env sto))
     (match fun-val
       [(CloV params body closure-env)
        (cond
          [(equal? (length params) (length arg-vals))
           (interp body (extend-env params arg-vals closure-env sto) sto)]
          [else (error 'interp "DRMG: Number of arguments does not match in ~v" e)])]
       [(PrimV op) (interp-prim op arg-vals)]
       [_ (error 'interp "DRMG: Attempted to call a non-function in ~v" e)])]))

;evaluates a list of expressions left to right into a list of values
(define (interp-args [args : (Listof ExprC)] [env : Env] [sto : Store]) : (Listof Value)
  (match args
    ['() '()]
    [(cons a rest-args)
     (define v (interp a env sto))
     (cons v (interp-args rest-args env sto))]))

;evaluates a non-empty sequence of expressions left to right, returning the last value
(define (interp-seq [first-e : ExprC] [rest-es : (Listof ExprC)] [env : Env] [sto : Store]) : Value
  (define v (interp first-e env sto))
  (match rest-es
    ['() v]
    [(cons next more) (interp-seq next more env sto)]))

;binds each parameter to a fresh store location holding its value
(define (extend-env [params : (Listof Symbol)] [vals : (Listof Value)] [env : Env] [sto : Store]) : Env
  (match* (params vals)
    [('() '()) env]
    [((cons p p-rest) (cons v v-rest))
     (define location (allocate sto 1))
     (vector-set! sto location v)
     (extend-env p-rest v-rest (cons (Bind p location) env) sto)]
    [(_ _) (error 'extend-env "DRMG: parameter/argument count mismatch")]))

;---- interp tests (direct on ExprC)
(define sto-ext : Store (make-initial-store 100))
(define env-ext (extend-env '(a b) (list (NumV 1) (StrV "two")) top-env sto-ext))
(check-equal? (fetch sto-ext (lookup 'b env-ext)) (StrV "two"))
(check-exn #rx"DRMG" (lambda () (extend-env '(a b) (list (NumV 1)) top-env (make-initial-store 100))))

(define sto-x : Store (make-initial-store 100))
(define x-loc : Location (allocate sto-x 1))
(vector-set! sto-x x-loc (NumV 4))
(define env-x : Env (cons (Bind 'x x-loc) top-env))

(check-equal? (interp (NumC 5) top-env (make-initial-store 100)) (NumV 5))
(check-equal? (interp (StrC "hello") top-env (make-initial-store 100)) (StrV "hello"))
(check-equal? (interp (IdC 'x) env-x sto-x) (NumV 4))
(check-equal? (interp (IdC '+) top-env (make-initial-store 100)) (PrimV '+))
(check-equal? (interp (LamC '(y) (list (NumT)) (IdC 'y)) top-env (make-initial-store 100))
              (CloV '(y) (IdC 'y) top-env))
;parameter shadows the outer x
(check-equal? (interp (AppC (LamC '(x) (list (NumT)) (IdC 'x)) (list (NumC 10))) env-x sto-x)
              (NumV 10))
;body sees the outer x
(check-equal? (interp (AppC (LamC '(y) (list (NumT)) (IdC 'x)) (list (NumC 10))) env-x sto-x)
              (NumV 4))
(check-exn #rx"DRMG"
           (lambda () (interp (AppC (LamC '(x) (list (NumT)) (IdC 'x)) (list (NumC 1) (NumC 2)))
                              top-env (make-initial-store 100))))
(check-exn #rx"DRMG"
           (lambda () (interp (AppC (NumC 3) (list (NumC 1))) top-env (make-initial-store 100))))
(check-equal? (interp (If (IdC 'true) (NumC 1) (NumC 2)) top-env (make-initial-store 100)) (NumV 1))
(check-equal? (interp (If (IdC 'false) (NumC 1) (NumC 2)) top-env (make-initial-store 100)) (NumV 2))
(check-exn #rx"DRMG"
           (lambda () (interp (If (NumC 1) (NumC 2) (NumC 3)) top-env (make-initial-store 100))))
(check-equal? (interp (RocalC 'x (NumT) (NumC 3) (IdC 'x)) top-env (make-initial-store 100))
              (NumV 3))
(check-equal? (interp (BeginC (NumC 1) (list (NumC 2) (StrC "end"))) top-env (make-initial-store 100))
              (StrV "end"))
(check-equal? (interp (BeginC (NumC 1) '()) top-env (make-initial-store 100)) (NumV 1))
(check-exn #rx"DRMG"
           (lambda () (interp (MakeArrayC (NumC 0) (NumC 1)) top-env (make-initial-store 100))))
(check-exn #rx"DRMG"
           (lambda () (interp (MakeArrayC (StrC "a") (NumC 1)) top-env (make-initial-store 100))))
(check-exn #rx"DRMG"
           (lambda () (interp (ArefC (NumC 1) (NumC 0)) top-env (make-initial-store 100))))
(check-exn #rx"DRMG"
           (lambda () (interp (AsetC (NumC 1) (NumC 0) (NumC 0)) top-env (make-initial-store 100))))

;---------------------------- Top Interp ----------------------------

;parses, type-checks, interprets and serializes a program (memory size 2000)
(define (top-interp [s : Sexp]) : String
  (define expr (parse s))
  (type-check expr base-tenv)
  (serialize (interp expr top-env (make-initial-store 2000))))
 
(check-equal? (top-interp "hi") "\"hi\"")
(check-equal? (top-interp 'true) "true")
(check-equal? (top-interp 'false) "false")
(check-equal? (top-interp '{if {<= {* 5 2} 11} 10 11}) "10")
(check-equal? (top-interp '{local [x : Real = 4] in {+ x 4}}) "8")
(check-equal? (top-interp '{local [z : Real = {+ 9 14}] [y : Real = 98] in {+ z y}}) "121")
(check-equal? (top-interp '{local [func : {Real -> Real} = {% [x : Real] -> {+ x 5}}] in {func 5}}) "10")
(check-equal? (top-interp '{% [x : Real] -> {+ x 1}}) "#<procedure>")
(check-equal? (top-interp '{{% [x : Real] -> {+ x 1}} 4}) "5")
(check-equal? (top-interp '{{% -> {+ 4 10}}}) "14")
(check-equal? (top-interp '{num-eq? 3 3}) "true")
(check-equal? (top-interp '{str-eq? "a" "b"}) "false")
(check-equal? (top-interp '{strlen "hello"}) "5")
(check-equal? (top-interp '{substring "hello" 1 3}) "\"el\"")
(check-equal? (top-interp '+) "#<primop>")
;recursion
(check-equal? (top-interp '{rocal [f : {Real -> Real} = {% [n : Real] -> {if {<= n 0} 0 {+ n {f {- n 1}}}}}]
                            in {f 3}})
              "6")
;the assignment's example (written with the single-binding grammar)
(check-equal? (top-interp '{rocal [square-helper : {Real -> Real} =
                                   {% [n : Real] -> {if {<= n 0} 0 {+ n {square-helper {- n 2}}}}}]
                            in {local [square : {Real -> Real} =
                                       {% [n : Real] -> {square-helper {- {* 2 n} 1}}}]
                                 in {square 13}}})
              "169")
;begin and arrays
(check-equal? (top-interp '{begin 1 2 3}) "3")
(check-equal? (top-interp '{aref {make-array 3 7} 2}) "7")
(check-equal? (top-interp '{local [a : {Arr Real} = {make-array 3 0}]
                            in {begin {aset! a 0 5} {aset! a 2 9} {+ {aref a 0} {aref a 2}}}})
              "14")
(check-equal? (top-interp '{aset! {make-array 2 0} 0 1}) "null")
(check-equal? (top-interp '{make-array 2 0}) "#<array>")
;evaluation of both begin pieces happens in order
(check-equal? (top-interp '{local [a : {Arr Real} = {make-array 1 1}]
                            in {begin {aset! a 0 {+ {aref a 0} 1}}
                                      {aset! a 0 {* {aref a 0} 10}}
                                      {aref a 0}}})
              "20")
;higher-order
(check-equal? (top-interp '{{% [f : {Real -> Real}] [x : Real] -> {f {f x}}}
                            {% [n : Real] -> {* n 2}} 3})
              "12")
;runtime errors
(check-exn #rx"DRMG" (lambda () (top-interp '{/ 1 0})))
(check-exn #rx"DRMG" (lambda () (top-interp '{aref {make-array 2 0} 2})))
(check-exn #rx"DRMG" (lambda () (top-interp '{aref {make-array 2 0} -1})))
(check-exn #rx"DRMG" (lambda () (top-interp '{make-array 0 0})))
(check-exn #rx"DRMG" (lambda () (top-interp '{make-array 5000 0})))
(check-exn #rx"DRMG" (lambda () (top-interp '{substring "hi" 1 5})))
;type errors are caught before running
(check-exn #rx"DRMG" (lambda () (top-interp '{+ 1 "a"})))
(check-exn #rx"DRMG" (lambda () (top-interp '{if 1 2 3})))
(check-exn #rx"DRMG" (lambda () (top-interp '{{% [x : Real] -> x} "s"})))
(check-exn #rx"DRMG" (lambda () (top-interp 'undefined-var)))
;parse errors
(check-exn #rx"DRMG" (lambda () (top-interp '{if true 1})))
