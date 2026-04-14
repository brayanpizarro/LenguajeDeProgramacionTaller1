#lang racket

;; ============================================================
;; Calculadora con Excepciones Personalizadas - DrRacket
;; ============================================================

;; === Definición de excepciones personalizadas ===

;; Excepción base de la calculadora
(struct exn:fail:calculadora exn:fail ()
  #:extra-constructor-name make-exn:fail:calculadora
  #:transparent)

;; División por cero
(struct exn:fail:calculadora:division-cero exn:fail:calculadora ()
  #:extra-constructor-name make-exn:fail:calculadora:division-cero
  #:transparent)

;; Argumento inválido (no es número)
(struct exn:fail:calculadora:argumento-invalido exn:fail:calculadora ()
  #:extra-constructor-name make-exn:fail:calculadora:argumento-invalido
  #:transparent)

;; Operación desconocida
(struct exn:fail:calculadora:operacion-desconocida exn:fail:calculadora ()
  #:extra-constructor-name make-exn:fail:calculadora:operacion-desconocida
  #:transparent)


;; === Funciones para lanzar excepciones ===

(define (lanzar-division-cero)
  (raise (make-exn:fail:calculadora:division-cero
          "Error: División por cero no está permitida."
          (current-continuation-marks))))

(define (lanzar-argumento-invalido a b)
  (raise (make-exn:fail:calculadora:argumento-invalido
          (format "Error: Los argumentos deben ser números. Recibido: ~a y ~a" a b)
          (current-continuation-marks))))

(define (lanzar-operacion-desconocida op)
  (raise (make-exn:fail:calculadora:operacion-desconocida
          (format "Error: Operación desconocida '~a'. Use: +, -, *, /" op)
          (current-continuation-marks))))


;; === Validación ===

(define (validar-numeros a b)
  (unless (and (number? a) (number? b))
    (lanzar-argumento-invalido a b)))


;; === Operaciones de la calculadora ===

(define (calcular op a b)
  (validar-numeros a b)
  (cond
    [(equal? op '+) (+ a b)]
    [(equal? op '-) (- a b)]
    [(equal? op '*) (* a b)]
    [(equal? op '/)
     (when (= b 0)
       (lanzar-division-cero))
     (/ a b)]
    [else (lanzar-operacion-desconocida op)]))


;; === Wrapper con manejo de excepciones ===

(define (calcular-seguro op a b)
  (with-handlers
    ([exn:fail:calculadora:division-cero?
      (lambda (e)
        (displayln (exn-message e))
        #f)]
     [exn:fail:calculadora:argumento-invalido?
      (lambda (e)
        (displayln (exn-message e))
        #f)]
     [exn:fail:calculadora:operacion-desconocida?
      (lambda (e)
        (displayln (exn-message e))
        #f)])
    (calcular op a b)))


;; === Pruebas ===

(displayln "============================================")
(displayln " Calculadora con Excepciones Personalizadas")
(displayln "============================================")

(displayln "\n-- Operaciones válidas --")
(displayln (format "  10 + 5  = ~a" (calcular-seguro '+ 10 5)))
(displayln (format "  10 - 3  = ~a" (calcular-seguro '- 10 3)))
(displayln (format "   4 * 7  = ~a" (calcular-seguro '* 4 7)))
(displayln (format "  15 / 3  = ~a" (calcular-seguro '/ 15 3)))

(displayln "\n-- Manejo de errores --")
(calcular-seguro '/ 10 0)          ; División por cero
(calcular-seguro '+ "hola" 5)      ; Argumento inválido
(calcular-seguro '% 10 3)          ; Operación desconocida
