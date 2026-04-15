#lang racket

;; ==========================================
;; 1. DEFINICIÓN DE LA EXCEPCIÓN PERSONALIZADA
;; ==========================================
;; Hereda de la estructura base 'exn:fail'. 
;; Le agregamos un campo extra 'bad-input' para guardar qué fue exactamente lo que falló.
(struct exn:fail:calc exn:fail (bad-input) #:transparent)

;; Función auxiliar para facilitar el levantamiento (raise) de la excepción
(define (raise-calc-error msg bad-input)
  (raise (exn:fail:calc msg (current-continuation-marks) bad-input)))

;; ==========================================
;; 2. LÓGICA DE LA CALCULADORA
;; ==========================================
(define (realizar-operacion n1 op n2)
  (cond
    [(equal? op "+") (+ n1 n2)]
    [(equal? op "-") (- n1 n2)]
    [(equal? op "*") (* n1 n2)]
    [(equal? op "/")
     (if (= n2 0)
         ;; Elevamos la excepción si hay un intento de división por cero
         (raise-calc-error "Error Matemático: División por cero no permitida." n2)
         (/ n1 n2))]
    [else
     ;; Elevamos la excepción si el operador no es uno de los 4 básicos
     (raise-calc-error "Error de Operador: Símbolo matemático no reconocido." op)]))

;; ==========================================
;; 3. PROGRAMA PRINCIPAL E INTERACCIÓN
;; ==========================================
(define (iniciar-calculadora)
  (displayln "========================================")
  (displayln "      CALCULADORA CON EXCEPCIONES       ")
  (displayln "========================================")
  (displayln "Operadores soportados: +  -  * /")
  (displayln "Escribe 'salir' en el primer número para terminar.\n")
  (loop-calculadora))

(define (loop-calculadora)
  (display "Ingrese el primer número: ")
  (define input1 (string-trim (read-line)))

  (cond
    ;; Condición de salida normal del programa
    [(equal? (string-downcase input1) "salir")
     (displayln "Saliendo de la calculadora... ¡Éxito en el taller!")]
    
    [else
     (display "Ingrese el operador (+, -, *, /): ")
     (define op (string-trim (read-line)))

     (display "Ingrese el segundo número: ")
     (define input2 (string-trim (read-line)))

     ;; Convertimos los inputs a números. Si ingresan letras, esto retorna #f
     (define num1 (string->number input1))
     (define num2 (string->number input2))

     ;; ----------------------------------------
     ;; BLOQUE DE MANEJO DE EXCEPCIONES
     ;; ----------------------------------------
     (with-handlers
         ;; Capturador: Atrapa exclusivamente nuestra excepción personalizada
         ([exn:fail:calc?
           (lambda (ex)
             (displayln "\n>> [EXCEPCIÓN PERSONALIZADA CAPTURADA] <<")
             (printf "Motivo: ~a\n" (exn-message ex))
             (printf "Input conflictivo: ~v\n" (exn:fail:calc-bad-input ex))
             (displayln "El programa se ha recuperado del error y continuará funcionando.\n"))]
          
          ;; Capturador genérico: Por si ocurre un error estándar de Racket no previsto
          [exn:fail?
           (lambda (ex)
             (displayln "\n>> [ERROR DEL SISTEMA] <<")
             (displayln (exn-message ex)))])

       ;; --- Bloque "Try" (Lo que intentamos ejecutar) ---
       (cond
         [(or (not num1) (not num2))
          ;; Si string->number devolvió #f, el usuario metió texto en vez de números. Elevamos error.
          (raise-calc-error "Error de Formato: Debes ingresar valores numéricos válidos." (list input1 input2))]
         [else
          ;; Si todo está bien, calculamos y mostramos en pantalla
          (define resultado (realizar-operacion num1 op num2))
          (printf "\n=== RESULTADO: ~a ~a ~a = ~a ===\n\n" num1 op num2 resultado)]))

     ;; El programa vuelve a llamarse a sí mismo recursivamente para seguir vivo
     (displayln "----------------------------------------")
     (loop-calculadora)]))

;; Iniciar la ejecución
(iniciar-calculadora)