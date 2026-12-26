(defun c:CUADRO ( / p a h s x y)
  (setq p (getpoint "\nEsquina inferior izquierda: "))
  (if p
    (progn
      (initget 7)
      (setq a (getreal "\nAncho: "))
      (initget 7)
      (setq h (getreal "\nAlto: "))
      (setq x (car p)
            y (cadr p)
            s (* 0.15 (min a h)))
      ;; Rectangulo
      (command "_.RECTANG" "_non" p "_non" (list (+ x a) (+ y h)))
      ;; Cota horizontal, abajo
      (command "_.DIMLINEAR" "_non" p "_non" (list (+ x a) y)
               "_H" "_non" (list (+ x (/ a 2.0)) (- y s)))
      ;; Cota vertical, a la izquierda
      (command "_.DIMLINEAR" "_non" p "_non" (list x (+ y h))
               "_V" "_non" (list (- x s) (+ y (/ h 2.0))))
      (princ "\nListo, cuadro acotado.")
    )
  )
  (princ)
)
(princ "\nCargado. Escribe CUADRO para usarlo.")
(princ)