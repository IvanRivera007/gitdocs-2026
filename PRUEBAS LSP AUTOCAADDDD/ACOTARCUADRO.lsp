(defun c:ACOTARCUADRO ( / *error* vars old restaurar vertices cota
                          ss i pts lista h def cen)
  (setq vars '("CMDECHO" "DIMSCALE" "DIMBLK" "DIMLUNIT" "DIMDEC" "DIMZIN")
        old  (mapcar 'getvar vars))

  ;; Devuelve la configuracion original
  (defun restaurar ()
    (mapcar '(lambda (v x)
               (setvar v (if (and (= v "DIMBLK") (= x "")) "." x)))
            vars old))

  (defun *error* (msg)
    (restaurar)
    (princ (strcat "\nCancelado: " msg))
    (princ))

  ;; Obtiene las 4 esquinas, o nil si no es un cuadro cerrado
  (defun vertices (e / d z r cerrado)
    (setq d (entget e)
          z (cond ((cdr (assoc 38 d))) (0.0))
          cerrado (= 1 (logand 1 (cdr (assoc 70 d)))))
    (foreach g d
      (if (= (car g) 10)
        (setq r (cons (trans (list (cadr g) (caddr g) z) e 1) r))))
    (setq r (reverse r))
    (if (and (= (length r) 5) (equal (car r) (last r) 1e-6))
      (setq r (reverse (cdr (reverse r))) cerrado T))
    (if (and cerrado (= (length r) 4)) r))

  ;; De dos lados opuestos, acota el de abajo o el de la izquierda
  (defun cota (a b c d / m1 m2)
    (setq m1 (mapcar '(lambda (u v) (/ (+ u v) 2.0)) a b)
          m2 (mapcar '(lambda (u v) (/ (+ u v) 2.0)) c d))
    (if (> (+ (car m1) (cadr m1)) (+ (car m2) (cadr m2)))
      (setq a c b d m1 m2))
    (command "_.DIMALIGNED" "_non" a "_non" b
             "_non" (polar m1 (angle cen m1) (* 3.0 h))))

  (princ "\nSelecciona los cuadros y presiona Enter: ")
  (if (setq ss (ssget '((0 . "LWPOLYLINE"))))
    (progn
      (setq i 0)
      (repeat (sslength ss)
        (if (setq pts (vertices (ssname ss i)))
          (setq lista (cons pts lista)))
        (setq i (1+ i)))))

  (if lista
    (progn
      (setq pts (car lista)
            def (* 0.06 (min (distance (car pts) (cadr pts))
                             (distance (cadr pts) (caddr pts)))))
      (initget 6)
      (setq h (getreal (strcat "\nAltura del texto <" (rtos def 2 3) ">: ")))
      (if (null h) (setq h def))
      (setvar "CMDECHO" 0)
      (setvar "DIMSCALE" (/ h (getvar "DIMTXT")))
      (setvar "DIMBLK" "_ArchTick")
      (setvar "DIMLUNIT" 2)
      (setvar "DIMDEC" 2)
      (setvar "DIMZIN" 0)
      (foreach pts lista
        (setq cen (mapcar '(lambda (u v) (/ (+ u v) 2.0))
                          (car pts) (caddr pts)))
        (cota (nth 0 pts) (nth 1 pts) (nth 2 pts) (nth 3 pts))
        (cota (nth 1 pts) (nth 2 pts) (nth 3 pts) (nth 0 pts)))
      (restaurar)
      (princ (strcat "\nListo, cuadros acotados: " (itoa (length lista)))))
    (princ "\nNo se encontro ningun cuadro (polilinea cerrada de 4 lados)."))
  (princ)
)
(princ "\nCargado. Escribe ACOTARCUADRO para usarlo.")
(princ)