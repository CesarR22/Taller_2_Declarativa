#lang racket

;; Ejercicio 1 – Contar elementos positivos en una lista

(define lista-ej1 '(3 -2 7 0 -5 9))

(define (contar-positivos lista)
  (length (filter (lambda (x) (> x 0)) lista)))

(displayln "Ejercicio 1:")
(displayln (contar-positivos lista-ej1))
(newline)

;; Ejercicio 2 – Generar lista de cuadrados pares

(define lista-ej2 '(1 2 3 4 5 6 7 8))

(define (cuadrados-pares lista)
  (map (lambda (x) (* x x))
       (filter even? lista)))

(displayln "Ejercicio 2:")
(displayln (cuadrados-pares lista-ej2))
(newline)

;; Ejercicio 3 – Calcular el factorial de un número

(define (factorial n)
  (if (zero? n)
      1
      (* n (factorial (sub1 n)))))

(define n-ej3 5)

(displayln "Ejercicio 3:")
(displayln (factorial n-ej3))
(newline)

;; Ejercicio 4 – Elevar cada número al cubo

(define lista-ej4 '(2 3 4))

(define (elevar-al-cubo lista)
  (map (lambda (x) (* x x x)) lista))

(displayln "Ejercicio 4:")
(displayln (elevar-al-cubo lista-ej4))
(newline)

;; Ejercicio 5 – Sumar todos los elementos impares

(define lista-ej5 '(1 2 3 4 5 6 7))

(define (suma-impares lista)
  (foldl + 0 (filter odd? lista)))

(displayln "Ejercicio 5:")
(displayln (suma-impares lista-ej5))
(newline)

;; Ejercicio 6 – Determinar si una lista contiene números negativos

(define lista-ej6 '(5 9 -3 2))

(define (contiene-negativos? lista)
  (ormap (lambda (x) (< x 0)) lista))

(displayln "Ejercicio 6:")
(displayln (contiene-negativos? lista-ej6))
(newline)

;; Ejercicio 7 – Calcular la suma acumulada de una lista

(define lista-ej7 '(1 2 3 4))

(define (suma-acumulada lista)
  (define resultado
    (foldl (lambda (x acc)
             (let* ([suma (+ x (car acc))]
                    [lista-res (cons suma (cdr acc))])
               (cons suma lista-res)))
           (cons 0 '())
           lista))
  (reverse (cdr resultado))) 

(displayln "Ejercicio 7:")
(displayln (suma-acumulada lista-ej7))
(newline)

;; Ejercicio 8 – Concatenar cadenas de texto en una lista

(define lista-ej8 '("Hola" " " "Mundo"))

(define (concatenar-cadenas lista)
  (foldl (lambda (x acc)
           (string-append acc x)) 
         ""
         lista))

(displayln "Ejercicio 8:")
(displayln (concatenar-cadenas lista-ej8))
(newline)

;; Ejercicio 9 – Generar lista con el doble de los números mayores que 5

(define lista-ej9 '(3 6 8 2 10))

(define (doble-mayores-que5 lista)
  (map (lambda (x) (* 2 x))
       (filter (lambda (x) (> x 5)) lista)))

(displayln "Ejercicio 9:")
(displayln (doble-mayores-que5 lista-ej9))
(newline)

;; Ejercicio 10 – Invertir el orden de una lista

(define lista-ej10 '(1 2 3 4))

(define (invertir-lista lista)
  (foldl (lambda (x acc) (cons x acc))
         '()
         lista))

(displayln "Ejercicio 10:")
(displayln (invertir-lista lista-ej10))
(newline)

;; Ejercicio 11 – Función que recibe una función como parámetro

(define (cuadrado x) (* x x))
(define lista-ej11 '(1 2 3 4))

(define (aplicar-funcion-a-lista f lista)
  (map f lista))

(displayln "Ejercicio 11:")
(displayln (aplicar-funcion-a-lista cuadrado lista-ej11))
(newline)

;; Ejercicio 12 – Reto integrador

(define lista-ej12 '(3 8 10 4 9 2 7))

(define (promedio-mayores-a5 lista)
  (let* ([mayores (filter (lambda (x) (> x 5)) lista)]
         [suma (foldl + 0 mayores)]
         [cantidad (length mayores)])
    (/ (exact->inexact suma) cantidad))) 

(displayln "Ejercicio 12:")
(displayln (promedio-mayores-a5 lista-ej12))
(newline)
