;; ROTAREA.lsp - Ejercicio 1
;; Escribe el area de una polilinea cerrada dentro del plano.
;; Dibujo en metros: 1 unidad = 1 m.
;; Uso: cargar con APPLOAD y escribir ROTAREA.

(vl-load-com)                         ; activa las funciones vlax-

(defun c:ROTAREA (/ alto ent datos area pt)   ; "c:" lo convierte en comando

  ;; --- VALORES QUE PUEDES CAMBIAR ---
  (setq alto 0.25)                    ; altura del texto: 0.25 m = 2.5 mm a 1:100

  ;; 1. Pedir el objeto
  (setq ent (car (entsel "\nToca una polilinea cerrada: ")))

  (cond
    ;; 2. Revisar que se toco algo
    ((null ent)
      (princ "\nNo tocaste ningun objeto."))

    ;; 3. Revisar que sea polilinea
    ((/= "LWPOLYLINE" (cdr (assoc 0 (setq datos (entget ent)))))
      (princ "\nEso no es una polilinea."))

    ;; 4. Revisar que este cerrada
    ((= 0 (logand 1 (cdr (assoc 70 datos))))
      (princ "\nLa polilinea esta abierta. Cierrala con PEDIT."))

    ;; 5. Pedir el punto, calcular y escribir
    ((setq pt (getpoint "\nToca donde va el texto: "))
      (setq area (vlax-curve-getArea ent)
            pt   (trans pt 1 0))      ; pasa el punto a coordenadas universales
      (entmake
        (list
          '(0 . "TEXT")               ; tipo de objeto
          '(8 . "TEXTOS")             ; capa (se crea sola si no existe)
          (cons 10 pt)                ; punto base
          (cons 11 pt)                ; punto de alineacion
          (cons 40 alto)              ; altura
          (cons 1 (strcat "A = " (rtos area 2 2) " m2")) ; contenido, 2 decimales
          '(72 . 1)                   ; centrado horizontal
          '(73 . 2)))                 ; centrado vertical
      (princ (strcat "\nArea: " (rtos area 2 2) " m2")))
  )
  (princ)                             ; termina sin imprimir "nil"
)

(princ "\nListo. Escribe ROTAREA para usarlo.")
(princ)
