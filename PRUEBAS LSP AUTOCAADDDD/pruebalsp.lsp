(defun c:PRUEBA ( / p a h)
  (setq p (getpoint "\nEsquina inferior izquierda: "))
  (if p
    (progn
      (initget 7)
      (setq a (getreal "\nAncho: "))
      (initget 7)
      (setq h (getreal "\nAlto: "))
      (command "_.RECTANG" "_non" p "_non"
               (list (+ (car p) a) (+ (cadr p) h)))
      (princ "\nListo, rectangulo dibujado.")
    )
  )
  (princ)
)
(princ "\nCargado. Escribe PRUEBA para usarlo.")
(princ)