;; AREASIRREGULARES3.lsp
;; Plano de areas acotado para terrenos de CUALQUIER forma: lados inclinados,
;; 3, 4, 5 o mas esquinas, formas en L y lados curvos. Tambien sirve para rectangulos.
;; Hoja 1: terreno, area construida, areas libres, cotas y cuadro RESUMEN DE AREAS.
;; Version 3: cada nivel puede tener un area construida distinta (primer, segundo, tercer nivel...).
;; Hoja 2: copia con AL en las areas libres (rayado rojo invertido) y #N en lo construido.
;; Dibujo en metros: 1 unidad = 1 m. No modifica el plano original.
;;
;; Uso: APPLOAD, cargar este archivo y escribir AREASIRREGULARES3 (en la pestana Model).
;; Cada area (terreno o area libre) se puede marcar de dos formas:
;;   a) tocando sus esquinas en orden, dando la vuelta, y Enter para terminar
;;      (si solo tocas 2 esquinas opuestas, hace un rectangulo). D = deshacer la ultima.
;;   b) escribiendo S y tocando una polilinea ya dibujada (necesario si hay curvas).
;; Las esquinas se tocan en la CARA EXTERNA de los muros, no en los ejes.
;; Lo que NO marques como area libre se cuenta como area construida del primer nivel.
;; Los demas niveles se marcan en su propia planta, o se escriben sus m2.
;; Se puede tener cargado junto con AREASVERSION5 y AREASIRREGULARES: no se estorban.

(vl-load-com)

;; ---------- VALORES QUE PUEDES CAMBIAR (en mm sobre el papel) ----------
(setq *ai3-papel*  "OFICIO"          ; texto que debe contener el nombre del papel
      *ai3-ancho*  200.0             ; ancho del marco
      *ai3-alto*   314.0             ; alto del marco
      *ai3-texto*  2.5               ; altura de textos y cotas
      *ai3-estilo* "monochrome.ctb"  ; tabla de plumillas
      *ai3-tol*    0.02)             ; tolerancia en METROS para decir que dos lineas se tocan

;; ---------- GEOMETRIA ----------
;; Un contorno es una lista de esquinas (x y curva). curva = 0 si el lado que sale de
;; esa esquina es recto; si es arco, es el "bulge" de la polilinea.
(defun ai3:minx (l) (apply 'min (mapcar 'car l)))
(defun ai3:maxx (l) (apply 'max (mapcar 'car l)))
(defun ai3:miny (l) (apply 'min (mapcar 'cadr l)))
(defun ai3:maxy (l) (apply 'max (mapcar 'cadr l)))
(defun ai3:red (n) (/ (fix (+ (* n 100.0) 0.5)) 100.0))     ; redondea a 2 decimales
(defun ai3:xy (p) (list (car p) (cadr p)))
(defun ai3:curvo (p) (> (abs (caddr p)) 1e-6))
(defun ai3:sig (i l) (nth (rem (1+ i) (length l)) l))       ; esquina siguiente a la i
(defun ai3:entre (a b f)                                    ; punto a una fraccion f de a-b
  (list (+ (car a) (* f (- (car b) (car a)))) (+ (cadr a) (* f (- (cadr b) (cadr a))))))
(defun ai3:mover (l ox oy)
  (mapcar '(lambda (p) (append (list (+ (car p) ox) (+ (cadr p) oy)) (cddr p))) l))
(defun ai3:ordena (l) (mapcar '(lambda (i) (nth i l)) (vl-sort-i l '<))) ; sin perder repetidos

(defun ai3:arco (a b / c g m h)                             ; (centro radio angulo-con-signo)
  (setq g (caddr a)
        c (distance (ai3:xy a) (ai3:xy b))
        m (ai3:entre a b 0.5)
        h (/ (- 1.0 (* g g)) (* 4.0 g)))
  (list (list (- (car m) (* h (- (cadr b) (cadr a))))
              (+ (cadr m) (* h (- (car b) (car a)))))
        (/ (* c (+ 1.0 (* g g))) (* 4.0 (abs g)))
        (* 4.0 (atan g))))

(defun ai3:enarco (a b f / r)                               ; punto sobre el arco a-b
  (setq r (ai3:arco a b))
  (ai3:xy (polar (car r) (+ (angle (car r) (ai3:xy a)) (* f (caddr r))) (cadr r))))

(defun ai3:largo (a b / r)                                  ; largo del lado, recto o curvo
  (if (ai3:curvo a)
    (progn (setq r (ai3:arco a b)) (* (cadr r) (abs (caddr r))))
    (distance (ai3:xy a) (ai3:xy b))))

(defun ai3:perim (l / i s)
  (setq i 0 s 0.0)
  (foreach p l (setq s (+ s (ai3:largo p (ai3:sig i l))) i (1+ i)))
  s)

(defun ai3:areasig (l / s i b r)                            ; area exacta con signo
  (setq s 0.0 i 0)
  (foreach a l
    (setq b (ai3:sig i l)
          s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a))))
          i (1+ i))
    (if (ai3:curvo a)                                       ; segmento circular
      (setq r (ai3:arco a b)
            s (+ s (* (cadr r) (cadr r) (- (caddr r) (sin (caddr r))))))))
  (/ s 2.0))

(defun ai3:recta (l / r i j n b)                            ; cambia los arcos por tramos cortos
  (setq i 0)
  (foreach a l
    (setq r (cons (ai3:xy a) r) b (ai3:sig i l) i (1+ i))
    (if (ai3:curvo a)
      (progn
        (setq n (1+ (fix (/ (abs (* 4.0 (atan (caddr a)))) 0.035))) j 1)
        (while (< j n)
          (setq r (cons (ai3:enarco a b (/ (float j) n)) r) j (1+ j))))))
  (reverse r))

(defun ai3:rectp (l)                                        ; rectangulo sin giro?
  (and (= 4 (length l))
       (not (vl-some 'ai3:curvo l))
       (equal (abs (ai3:areasig l))
              (* (- (ai3:maxx l) (ai3:minx l)) (- (ai3:maxy l) (ai3:miny l)))
              1e-4)))

(defun ai3:dentro (p l / a r)                               ; punto dentro del contorno?
  (setq a (last l))
  (foreach b l
    (if (and (if (> (cadr a) (cadr p)) (<= (cadr b) (cadr p)) (> (cadr b) (cadr p)))
             (< (car p)
                (+ (car a)
                   (/ (* (- (car b) (car a)) (- (cadr p) (cadr a)))
                      (- (cadr b) (cadr a))))))
      (setq r (not r)))
    (setq a b))
  r)

(defun ai3:dseg (p a b / dx dy q f)                         ; distancia de un punto a un lado
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) q (+ (* dx dx) (* dy dy))
        f (if (> q 1e-12)
            (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) q)
            0.0)
        f (max 0.0 (min 1.0 f)))
  (distance (ai3:xy p) (ai3:entre a b f)))

(defun ai3:dborde (p l / a d)                               ; distancia al borde del contorno
  (setq a (last l) d 1e99)
  (foreach b l (setq d (min d (ai3:dseg p a b)) a b))
  d)

(defun ai3:cruz (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr a))) (* (- (cadr b) (cadr a)) (- (car c) (car a)))))

(defun ai3:cruzado (l / i j n a b c d r)                    ; el contorno se corta a si mismo?
  (setq n (length l) i 0)
  (while (and (not r) (< i (- n 2)))
    (setq a (nth i l) b (nth (1+ i) l) j (+ i 2))
    (while (and (not r) (< j n))
      (if (not (and (= i 0) (= j (1- n))))
        (progn
          (setq c (nth j l) d (ai3:sig j l))
          (if (and (< (* (ai3:cruz a b c) (ai3:cruz a b d)) -1e-9)
                   (< (* (ai3:cruz c d a) (ai3:cruz c d b)) -1e-9))
            (setq r T))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  r)

(defun ai3:muestras (l / a r i n)                           ; puntos repartidos en el borde
  (setq a (last l))
  (foreach b l
    (setq n (max 1 (min 40 (fix (/ (distance a b) 0.10)))) i 0)
    (while (< i n)
      (setq r (cons (ai3:entre a b (/ (float i) n)) r) i (1+ i)))
    (setq a b))
  r)

(defun ai3:sesale (a terr)                                  ; el area libre a sale del terreno?
  (or (vl-some '(lambda (p) (and (not (ai3:dentro p terr)) (> (ai3:dborde p terr) *ai3-tol*)))
               (ai3:muestras a))
      (vl-some '(lambda (p) (and (ai3:dentro p a) (> (ai3:dborde p a) *ai3-tol*))) terr)))

(defun ai3:encima (a b)                                     ; dos areas libres se enciman?
  (or (vl-some '(lambda (p) (and (ai3:dentro p b) (> (ai3:dborde p b) *ai3-tol*)))
               (cons (cdr (ai3:polo a nil 1.0 1.0 1e99)) (ai3:muestras a)))
      (vl-some '(lambda (p) (and (ai3:dentro p a) (> (ai3:dborde p a) *ai3-tol*)))
               (cons (cdr (ai3:polo b nil 1.0 1.0 1e99)) (ai3:muestras b)))))

;; ---------- LUGAR PARA LOS ROTULOS ----------
;; Busca el punto mas holgado dentro de terr y fuera de libres (contornos sin arcos).
;; fx, fy: proporcion del texto. basta: holgura suficiente; de los puntos que la
;; tienen se queda con el mas cercano al centro. Devuelve (holgura x y).
(defun ai3:barre (x0 y0 dx dy n / i j p s q ls a pena)
  (setq i 0)
  (while (<= i n)
    (setq j 0)
    (while (<= j n)
      (setq p (list (+ x0 (* i dx)) (+ y0 (* j dy))))
      (if (and (ai3:dentro p terr)
               (not (vl-some '(lambda (h) (ai3:dentro p h)) libres)))
        (progn
          (setq s 1e99 ls bordes q (list (/ (car p) fx) (/ (cadr p) fy))
                pena (* 0.02 (distance p centro)))
          (while (and ls (> (- s pena) nota))
            (setq a (last (car ls)))
            (foreach b (car ls) (setq s (min s (ai3:dseg q a b)) a b))
            (setq ls (cdr ls)))
          (if (> (- (min s basta) pena) (+ nota 1e-6))
            (setq mejor (cons s p) nota (- (min s basta) pena)))))
      (setq j (1+ j)))
    (setq i (1+ i))))

(defun ai3:polo (terr libres fx fy basta / mejor nota centro bordes x0 y0 dx dy)
  (setq bordes (mapcar '(lambda (l) (mapcar '(lambda (p) (list (/ (car p) fx) (/ (cadr p) fy))) l))
                       (cons terr libres))
        x0 (ai3:minx terr) y0 (ai3:miny terr)
        dx (/ (- (ai3:maxx terr) x0) 28.0)
        dy (/ (- (ai3:maxy terr) y0) 28.0)
        centro (list (+ x0 (* 14.0 dx)) (+ y0 (* 14.0 dy)))
        nota -1e99
        mejor (cons 0.0 (ai3:entre (car terr) (caddr terr) 0.5)))
  (ai3:barre x0 y0 dx dy 28)
  (ai3:barre (- (cadr mejor) dx) (- (caddr mejor) dy) (/ dx 5.0) (/ dy 5.0) 10)
  mejor)

;; Devuelve (x y altura giro) para un texto de "letras" x "lineas"; aire = espacio extra
(defun ai3:lugar (terr libres letras lineas altmax aire / mh f a b ha hb basta)
  (setq mh (+ 0.8 (* 0.83 (1- lineas)))
        f  (max 1.0 (/ (+ (* 0.42 letras altmax) aire) (+ (* mh altmax) aire)))
        basta (* 1.42 (+ aire (* mh altmax)))
        a  (ai3:polo terr libres f 1.0 basta)
        ha (/ (car a) (* 1.42 mh)))
  (cond
    ((and (> aire 0.0) (< (car a) basta))                  ; no hay tanto espacio: menos aire
      (ai3:lugar terr libres letras lineas altmax (if (> aire (* 4.0 k)) (* 0.8 aire) 0.0)))
    (T
      (if (< ha altmax)                                    ; no cabe acostado: probar parado
        (setq b (ai3:polo terr libres 1.0 f basta) hb (/ (car b) (* 1.42 mh))))
      (if (and b (> (min hb altmax) (* 1.3 ha)))
        (list (cadr b) (caddr b) (max (* 1.2 k) (min altmax hb)) (/ pi 2.0))
        (list (cadr a) (caddr a) (max (* 1.2 k) (min altmax ha)) 0.0)))))

;; ---------- PEDIR CONTORNOS ----------
(defun ai3:limpia (l / r)                                   ; quita esquinas repetidas
  (foreach p l
    (if (and r (equal (ai3:xy p) (ai3:xy (car r)) 0.001)) (setq r (cdr r)))
    (setq r (cons p r)))
  (if (and (cdr r) (equal (ai3:xy (car r)) (ai3:xy (last r)) 0.001)) (setq r (cdr r)))
  (reverse r))

(defun ai3:polilinea (/ s e d tipo l g inv cerrada v)       ; contorno de una polilinea dibujada
  (setvar "ERRNO" 0)
  (while (and (null l) (not (= 52 (getvar "ERRNO"))))
    (setq s (entsel "\n  Toca la polilinea cerrada <Enter = regresar>: "))
    (if s
      (progn
        (setq e (car s) d (entget e) tipo (cdr (assoc 0 d))
              inv (and (assoc 210 d) (< (cadddr (assoc 210 d)) 0.0))
              cerrada (and (assoc 70 d) (= 1 (logand 1 (cdr (assoc 70 d))))))
        (cond
          ((= tipo "LWPOLYLINE")
            (foreach x d
              (cond
                ((= 10 (car x)) (setq l (cons (list (cadr x) (caddr x) 0.0) l)))
                ((and l (= 42 (car x)))
                  (setq l (cons (list (caar l) (cadar l) (cdr x)) (cdr l)))))))
          ((= tipo "POLYLINE")
            (setq v (entnext e))
            (while (and v (= "VERTEX" (cdr (assoc 0 (setq g (entget v))))))
              (if (= 0 (logand 16 (cdr (assoc 70 g))))
                (setq l (cons (list (cadr (assoc 10 g)) (caddr (assoc 10 g))
                                    (if (assoc 42 g) (cdr (assoc 42 g)) 0.0)) l)))
              (setq v (entnext v))))
          (T (princ "\n  Eso no es una polilinea. Unela con PEDIT (Join) o toca las esquinas.")
             (setvar "ERRNO" 0)))
        (if l
          (progn
            (if (not (or cerrada (equal (ai3:xy (car l)) (ai3:xy (last l)) 0.001)))
              (princ "\n  Aviso: estaba abierta; se cierra con un lado recto."))
            (setq l (reverse l))
            (if inv                                        ; polilinea dibujada en espejo
              (setq l (mapcar '(lambda (q) (list (- (car q)) (cadr q) (- (caddr q)))) l))))))
      (if (/= 52 (getvar "ERRNO")) (princ "\n  No tocaste nada."))))
  l)

(defun ai3:dibuja (l)                                       ; lineas guia mientras se marca
  (while (cdr l) (grdraw (car l) (cadr l) 1) (setq l (cdr l))))

(defun ai3:esquinas (p / l a b q seguir)                    ; esquinas tocadas una por una
  (setq l (list p) seguir T)
  (while seguir
    (initget "Deshacer")
    (setq q (getpoint (car l)
              "\n  Siguiente esquina (u opuesta) [Deshacer] <Enter = terminar>: "))
    (cond
      ((null q) (setq seguir nil))
      ((= q "Deshacer")
        (if (cdr l) (setq l (cdr l)) (princ "\n  Ya solo queda la primera esquina."))
        (redraw)
        (ai3:dibuja l))
      (T (grdraw (car l) q 1) (setq l (cons q l)))))
  (redraw)
  (setq l (reverse l))
  (if (= 2 (length l))
    (setq a (car l) b (cadr l)
          l (list a (list (car b) (cadr a) 0.0) b (list (car a) (cadr b) 0.0))))
  (mapcar '(lambda (q) (setq q (trans q 1 0)) (list (car q) (cadr q) 0.0)) l))

(defun ai3:contorno (msg extra / p l listo)                 ; extra = otra opcion que se devuelve tal cual
  (while (not listo)
    (initget (strcat "Seleccionar" extra))
    (setq p (getpoint msg) l nil)
    (cond
      ((null p) (setq listo T))
      ((= p "Escribir") (setq l p listo T))
      (T
        (setq l (if (= p "Seleccionar") (ai3:polilinea) (ai3:esquinas p)))
        (if l
          (progn
            (setq l (ai3:limpia l))
            (cond
              ((or (< (length l) 2) (< (abs (ai3:areasig l)) 0.001))
                (princ "\n  Faltan esquinas o el area es cero. Repite."))
              ((ai3:cruzado (ai3:recta l))
                (princ "\n  Los lados se cruzan. Toca las esquinas en orden, dando la vuelta. Repite."))
              (T (setq listo T)
                 (princ (strcat "\n  Area marcada: " (rtos (abs (ai3:areasig l)) 2 2) " m2, "
                                (itoa (length l)) " lados."))))))))
  )
  l)

;; Area construida de un nivel: una o varias partes marcadas, los m2 escritos,
;; o Enter para repetir la del nivel anterior.
(defun ai3:pidenivel (num anterior / partes p v r)
  (while (not r)
    (setq p (ai3:contorno
              (if partes
                (strcat "\nNIVEL " (itoa num)
                        " - otra parte construida o [Seleccionar polilinea] <Enter = ya esta completo>: ")
                (strcat "\nNIVEL " (itoa num)
                        " - primera esquina de lo construido o [Seleccionar polilinea/Escribir m2]"
                        " <Enter = igual al nivel anterior, " (rtos anterior 2 2) ">: "))
              (if partes "" " Escribir")))
    (cond
      ((null p) (setq r (if partes v anterior)))
      ((= p "Escribir")
        (initget 6)
        (if (setq v (getreal (strcat "\n  Area construida del nivel " (itoa num) " en m2: ")))
          (setq r (ai3:red v))))
      ((vl-some '(lambda (o) (ai3:encima (ai3:recta p) o)) partes)
        (princ "\n  Esa parte esta encima de otra del mismo nivel. No se tomo en cuenta."))
      (T (setq partes (cons (ai3:recta p) partes)
               v (+ (if v v 0.0) (ai3:red (abs (ai3:areasig p))))))))
  (princ (strcat "\n  Nivel " (itoa num) ": " (rtos r 2 2) " m2 construidos."))
  r)

;; ---------- CREAR OBJETOS ----------
(defun ai3:capa (nom col rgb)
  (if (not (tblsearch "LAYER" nom))
    (entmake
      (append
        (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord") (cons 2 nom) '(70 . 0) (cons 62 col))
        (if rgb (list (cons 420 rgb)))
        '((6 . "Continuous"))))))

(defun ai3:estilos (/ c d)
  (if (not (tblsearch "STYLE" "AL_ARIAL"))
    (entmake
      '((0 . "STYLE") (100 . "AcDbSymbolTableRecord") (100 . "AcDbTextStyleTableRecord")
        (2 . "AL_ARIAL") (70 . 0) (40 . 0.0) (41 . 1.0) (50 . 0.0) (71 . 0)
        (42 . 2.5) (3 . "arial.ttf") (4 . ""))))
  (setq destilo (strcat "AI_" (itoa esc)))                 ; un estilo de cota por escala
  (if (not (tblsearch "DIMSTYLE" destilo))
    (progn
      (setq d (list
            '(40 . 1.0)                                    ; escala general
            (cons 41 (* 1.5 k))                            ; tamano del punto
            (cons 42 (* 1.5 k))                            ; separacion de la linea
            (cons 44 (* 1.5 k))                            ; extension de la linea
            (cons 140 (* *ai3-texto* k))                    ; altura del texto
            (cons 147 (* 0.8 k))                           ; espacio alrededor del texto
            '(144 . 1.0) '(73 . 0) '(74 . 0) '(77 . 1) '(78 . 0)
            '(172 . 1) '(271 . 2) '(277 . 2) '(278 . 46)   ; 2 decimales con punto
            (cons 340 (tblobjname "STYLE" "AL_ARIAL")))
            c (list '(0 . "DIMSTYLE") '(100 . "AcDbSymbolTableRecord")
                    '(100 . "AcDbDimStyleTableRecord") (cons 2 destilo) '(70 . 0)))
      (if (null (entmake (append c '((69 . 1)) d)))        ; 69 = fondo detras del numero
        (entmake (append c d))))))

(defun ai3:poli (l capa ancho)                              ; respeta los lados curvos
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 capa)
            '(100 . "AcDbPolyline") (cons 90 (length l)) '(70 . 1) (cons 43 ancho))
      (apply 'append
        (mapcar '(lambda (p) (list (list 10 (car p) (cadr p)) (cons 42 (caddr p)))) l)))))

(defun ai3:rect (x1 y1 x2 y2 capa)
  (ai3:poli (list (list x1 y1 0.0) (list x2 y1 0.0) (list x2 y2 0.0) (list x1 y2 0.0)) capa 0.0))

(defun ai3:lazo (ent / a)                                   ; borde para un rayado
  (setq a (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element a 0 (vlax-ename->vla-object ent))
  (vlax-make-variant a))

(defun ai3:rayado (ent patron escala angulo capa / h)       ; angulo en radianes
  (setq h (vla-AddHatch ms 1 patron :vlax-true))
  (vla-AppendOuterLoop h (ai3:lazo ent))
  (vla-put-Layer h capa)
  (if (/= patron "SOLID")
    (progn (vla-put-PatternScale h escala)
           (vla-put-PatternAngle h angulo)))
  (vla-Evaluate h))

;; Raya a 45 grados solo lo construido: terreno menos areas libres, de cualquier forma.
;; Son lineas dentro de un bloque, para que se seleccionen como un solo objeto.
(defun ai3:construido (contornos / paso r l giro v vmax us a nom)
  (setq paso (* 3.175 k) r (sqrt 0.5)
        giro (mapcar '(lambda (c) (mapcar '(lambda (p) (list (* r (+ (car p) (cadr p)))
                                                            (* r (- (cadr p) (car p))))) c))
                     contornos)
        v    (+ (ai3:miny (car giro)) (* 0.5 paso))
        vmax (ai3:maxy (car giro)))
  (entmake '((0 . "BLOCK") (8 . "0") (2 . "*U") (70 . 1) (10 0.0 0.0 0.0)))
  (while (< v vmax)
    (setq us nil)
    (foreach c giro
      (setq a (last c))
      (foreach b c
        (if (if (> (cadr a) v) (<= (cadr b) v) (> (cadr b) v))
          (setq us (cons (+ (car a) (/ (* (- (car b) (car a)) (- v (cadr a)))
                                       (- (cadr b) (cadr a)))) us)))
        (setq a b)))
    (setq us (ai3:ordena us))
    (while (cdr us)
      (if (> (- (cadr us) (car us)) *ai3-tol*)
        (entmake
          (list '(0 . "LINE") '(8 . "AL_CONSTRUIDO")
                (list 10 (* r (- (car us) v)) (* r (+ (car us) v)) 0.0)
                (list 11 (* r (- (cadr us) v)) (* r (+ (cadr us) v)) 0.0))))
      (setq us (cddr us)))
    (setq v (+ v paso)))
  (if (setq nom (entmake '((0 . "ENDBLK") (8 . "0"))))
    (entmake (list '(0 . "INSERT") '(8 . "AL_CONSTRUIDO") (cons 2 nom) '(10 0.0 0.0 0.0)))))

;; just: 0 = izquierda, 1 = centro, 2 = derecha
(defun ai3:texto (x y alto just txt)
  (entmake
    (list '(0 . "TEXT") '(8 . "AL_TEXTOS") '(7 . "AL_ARIAL")
          (list 10 x y 0.0) (list 11 x y 0.0) (cons 40 alto) (cons 1 txt)
          (cons 72 just) '(73 . 2))))

(defun ai3:rotulo (p alto giro capa txt / m)                ; texto con fondo
  (setq m (vla-AddMText ms (vlax-3d-point (list (car p) (cadr p) 0.0)) 0.0 txt))
  (vla-put-Layer m capa)
  (vla-put-StyleName m "AL_ARIAL")
  (vla-put-Height m alto)
  (vla-put-AttachmentPoint m 5)                            ; centrado
  (vla-put-InsertionPoint m (vlax-3d-point (list (car p) (cadr p) 0.0)))
  (vla-put-Rotation m giro)
  (vl-catch-all-apply 'vla-put-BackgroundFill (list m :vlax-true)))

;; ---------- COTAS ----------
(defun ai3:cota (p1 p2 pt / d)
  (if (> (distance p1 p2) *ai3-tol*)
    (progn
      (setq d (vla-AddDimAligned ms
                (vlax-3d-point (list (car p1) (cadr p1) 0.0))
                (vlax-3d-point (list (car p2) (cadr p2) 0.0))
                (vlax-3d-point (list (car pt) (cadr pt) 0.0))))
      (vla-put-Layer d "AL_COTAS")
      (vla-put-StyleName d destilo)
      (vl-catch-all-apply 'vla-put-Arrowhead1Type (list d 3))   ; 3 = punto
      (vl-catch-all-apply 'vla-put-Arrowhead2Type (list d 3)))))

;; Cota paralela al lado a-b, hacia afuera del contorno (signo = giro del contorno)
(defun ai3:lado (a b signo dist / ang g)
  (setq ang (+ (angle (ai3:xy a) (ai3:xy b)) (if (> signo 0) (- (/ pi 2.0)) (/ pi 2.0))))
  (if (ai3:curvo a)
    (progn                                                 ; curva: se escribe el largo del arco
      (setq g (angle (ai3:xy a) (ai3:xy b)))
      (if (and (> g (+ (/ pi 2.0) 0.01)) (<= g (+ (* 1.5 pi) 0.01))) (setq g (- g pi)))
      (ai3:rotulo (polar (ai3:enarco a b 0.5) ang dist) (* *ai3-texto* k) g "AL_COTAS"
                 (strcat "ARCO " (rtos (ai3:largo a b) 2 2))))
    (ai3:cota (ai3:xy a) (ai3:xy b) (polar (ai3:entre a b 0.5) ang dist))))

(defun ai3:enborde (a b terrec)                             ; el lado a-b va sobre el lindero?
  (not (vl-some
         '(lambda (f)
            (> (ai3:dborde (if (ai3:curvo a) (ai3:enarco a b f) (ai3:entre a b f)) terrec) *ai3-tol*))
         '(0.0 0.25 0.5 0.75 1.0))))

(defun ai3:acotar (terr libres / i j s b ds ant hechas sl afuera op terrec c)
  ;; Linderos: tramos parciales donde llega un area libre, y la medida total
  (setq i 0 s (ai3:areasig terr) terrec (ai3:recta terr))
  (foreach a terr
    (setq b (ai3:sig i terr) i (1+ i) ds nil)
    (if (ai3:curvo a)
      (ai3:lado a b s (* 6.0 k))
      (progn
        (foreach l libres
          (foreach p l
            (if (and (< (ai3:dseg p a b) *ai3-tol*)
                     (> (distance (ai3:xy p) (ai3:xy a)) (* 2.0 *ai3-tol*))
                     (> (distance (ai3:xy p) (ai3:xy b)) (* 2.0 *ai3-tol*)))
              (setq ds (cons (distance (ai3:xy p) (ai3:xy a)) ds)))))
        (if ds
          (progn
            (setq ant 0.0 c (distance (ai3:xy a) (ai3:xy b)))
            (foreach v (append (ai3:ordena ds) (list c))
              (if (> (- v ant) *ai3-tol*)
                (progn
                  (ai3:lado (append (ai3:entre a b (/ ant c)) '(0.0)) (ai3:entre a b (/ v c))
                           s (* 8.0 k))
                  (setq ant v))))
            (ai3:lado a b s (* 15.0 k)))
          (ai3:lado a b s (* 8.0 k))))))
  ;; Lados interiores de las areas libres, sin repetir los compartidos
  (foreach l libres
    (setq sl (ai3:areasig l) i 0 op nil)
    (foreach a l                                           ; lados que ya tienen cota de lindero
      (if (ai3:enborde a (ai3:sig i l) terrec) (setq op (cons i op)))
      (setq i (1+ i)))
    (setq i 0)
    (foreach a l
      (setq b (ai3:sig i l) afuera (ai3:enborde a b terrec))
      (cond
        ((and afuera (ai3:curvo a))                         ; parte de un lindero curvo
          (if (not (vl-some '(lambda (q) (equal (ai3:largo a b) q 0.02))
                            (mapcar '(lambda (p) (setq j (vl-position p terr))
                                       (if (ai3:curvo p) (ai3:largo p (ai3:sig j terr)) -1.0))
                                    terr)))
            (ai3:lado a b sl (* -5.0 k))))
        (afuera)
        ((vl-some '(lambda (h)
                     (or (and (equal (ai3:xy a) (car h) 0.02) (equal (ai3:xy b) (cadr h) 0.02))
                         (and (equal (ai3:xy b) (car h) 0.02) (equal (ai3:xy a) (cadr h) 0.02))))
                  hechas)
          (setq op (cons i op)))
        ((and (ai3:rectp l) (member (rem (+ i 2) 4) op)))   ; el lado opuesto ya tiene cota
        (T                                                 ; hacia afuera, salvo que ahi haya
           (setq c (polar (if (ai3:curvo a) (ai3:enarco a b 0.5) (ai3:entre a b 0.5)) ; otra area libre mas chica
                          (+ (angle (ai3:xy a) (ai3:xy b)) (if (> sl 0) (- (/ pi 2.0)) (/ pi 2.0)))
                          k))
           (ai3:lado a b sl
             (if (vl-some '(lambda (o) (and (< (abs (ai3:areasig o)) (abs sl))
                                            (ai3:dentro c (ai3:recta o))))
                          libres)
               (* -5.0 k)
               (* 5.0 k)))
           (setq hechas (cons (list (ai3:xy a) (ai3:xy b)) hechas) op (cons i op))))
      (setq i (1+ i)))))

;; ---------- UNA HOJA COMPLETA ----------
;; copia = nil: verde, nombres, m2 y cuadro RESUMEN DE AREAS
;; copia = T  : rayado rojo invertido con AL, y #N en lo construido
(defun ai3:hoja (sx copia terr libres x1 y1 x2 y2 / ox oy i y tmp)
  ;; Mover las esquinas a la hoja
  (setq ox (- (+ sx (* k (/ *ai3-ancho* 2.0))) (/ (+ x1 x2) 2.0))
        oy (- (+ sy (* k (/ (+ *ai3-alto* tablah 32.0) 2.0))) (/ (+ y1 y2) 2.0))
        terr   (ai3:mover terr ox oy)
        libres (mapcar '(lambda (l) (ai3:mover l ox oy)) libres))

  ;; Marco, lo construido, areas libres y lindero
  (ai3:rect sx sy (+ sx (* k *ai3-ancho*)) (+ sy (* k *ai3-alto*)) "AL_MARCO")
  (ai3:construido (mapcar 'ai3:recta (cons terr libres)))
  (foreach a libres
    (setq tmp (ai3:poli a (if copia "AL_LIBRE_ROJO" "AL_LIBRE") 0.0))
    (if copia
      (ai3:rayado tmp "ANSI31" k (/ pi 2.0) "AL_LIBRE_ROJO")
      (ai3:rayado tmp "SOLID" 1.0 0.0 "AL_LIBRE"))
    (ai3:poli a "AL_TEXTOS" (* 0.3 k)))
  (ai3:poli terr "AL_LINDERO" (* 0.5 k))

  (ai3:acotar terr libres)

  ;; Rotulos
  (setq i 0)
  (foreach p (if copia lugal lugnom)
    (ai3:rotulo (list (+ (car p) ox) (+ (cadr p) oy)) (caddr p) (cadddr p) "AL_TEXTOS"
               (if copia "AL" (strcat (nth i nombres) "\\P" (rtos (nth i areas) 2 2) " m2")))
    (setq i (1+ i)))
  (setq tmp (if copia lugn lugcon))
  (ai3:rotulo (list (+ (car tmp) ox) (+ (cadr tmp) oy)) (caddr tmp) (cadddr tmp) "AL_TEXTOS"
             (if copia "#N" (strcat "AREA CONSTRUIDA\\P" (rtos acon 2 2) " m2")))

  ;; Titulo
  (setq y (+ sy (* k (+ tablah 22.0))) tmp (+ sx (* k *ai3-ancho* 0.5)))
  (ai3:texto tmp y (* 5.0 k) 1 (strcase titulo))
  (ai3:texto tmp (- y (* 7.0 k)) (* 3.0 k) 1 (strcat "ESC: 1 : " (itoa esc)))

  (if (not copia) (ai3:cuadro terr)))

;; ---------- CUADRO RESUMEN DE AREAS ----------
;; Medidas en mm de papel desde la esquina de la hoja. col = nil (color de la capa) o (indice rgb)
(defun ai3:color (col)
  (if col (list (cons 62 (car col)) (cons 420 (cadr col)))))

(defun ai3:ct (x y alto just txt col)                       ; texto
  (entmake
    (append (list '(0 . "TEXT") '(8 . "AL_TEXTOS")) (ai3:color col)
      (list '(7 . "AL_ARIAL")
            (list 10 (+ sx (* k x)) (+ sy (* k y)) 0.0) (list 11 (+ sx (* k x)) (+ sy (* k y)) 0.0)
            (cons 40 (* k alto)) (cons 1 txt) (cons 72 just) '(73 . 2)))))

(defun ai3:cl (xa ya xb yb col)                             ; linea
  (entmake
    (append (list '(0 . "LINE") '(8 . "AL_MARCO")) (ai3:color col)
      (list (list 10 (+ sx (* k xa)) (+ sy (* k ya)) 0.0)
            (list 11 (+ sx (* k xb)) (+ sy (* k yb)) 0.0)))))

(defun ai3:cf (xa ya xb yb col)                             ; fondo de color
  (entmake
    (append (list '(0 . "SOLID") '(8 . "AL_MARCO")) (ai3:color col)
      (mapcar '(lambda (c p) (list c (+ sx (* k (car p))) (+ sy (* k (cadr p))) 0.0))
              '(10 11 12 13)
              (list (list xa ya) (list xb ya) (list xa yb) (list xb yb))))))

(defun ai3:cr (xa ya xb yb)                                 ; recuadro
  (ai3:rect (+ sx (* k xa)) (+ sy (* k ya)) (+ sx (* k xb)) (+ sy (* k yb)) "AL_MARCO"))

(defun ai3:ch (xa ya xb yb paso inv col / c p q)            ; rayado a 45; inv = hacia el otro lado
  (setq c (+ (- ya xb) (* 0.5 paso)))
  (while (< c (- yb xa))
    (setq p (max xa (- ya c)) q (min xb (- yb c)))
    (if (> (- q p) 0.05)
      (if inv
        (ai3:cl (- (+ xa xb) p) (+ p c) (- (+ xa xb) q) (+ q c) col)
        (ai3:cl p (+ p c) q (+ q c) col)))
    (setq c (+ c paso))))

(defun ai3:cabe (txt alto ancho)                            ; achica la letra si no cabe
  (min alto (/ ancho (* 0.92 (max 1 (strlen txt))))))

(defun ai3:ordinal (i)
  (if (<= i 10)
    (strcat "AREA "
            (nth (1- i) '("PRIMER" "SEGUNDO" "TERCER" "CUARTO" "QUINTO"
                          "SEXTO" "SEPTIMO" "OCTAVO" "NOVENO" "DECIMO"))
            " NIVEL")
    (strcat "AREA NIVEL " (itoa i))))

(defun ai3:cuadro (terr / xa xb xm y yt alto i j m gris rojo verde claro oscuro negro blanco txt)
  (setq xa (- (/ *ai3-ancho* 2.0) 85.0) xb (+ xa 170.0) xm (+ xa 94.0)
        gris   '(8 9211020)                                ; lineas finas
        oscuro '(250 3227210)                              ; franja del titulo
        claro  '(254 14738922)                             ; franja de la sumatoria
        verde  '(3 11265203)                               ; verde de area libre
        rojo   '(1 12582912)
        negro  '(250 2105376)
        blanco '(7 16711422)
        yt (- tablah 6.0) y (- yt 9.0))
  ;; Titulo
  (ai3:cf xa y xb yt oscuro)
  (ai3:ct (/ (+ xa xb) 2.0) (+ y 4.5) 4.0 1 "RESUMEN DE AREAS" blanco)
  ;; Terreno
  (ai3:cl xa y xb y nil)
  (setq txt (if (ai3:rectp terr)
              (strcat "AREA DEL TERRENO  (" (rtos (- (ai3:maxx terr) (ai3:minx terr)) 2 2) " x "
                      (rtos (- (ai3:maxy terr) (ai3:miny terr)) 2 2) ")")
              (strcat "AREA DEL TERRENO  (PERIMETRO " (rtos (ai3:perim terr) 2 2) " m)")))
  (ai3:cr (+ xa 3.5) (- y 6.9) (+ xa 13.0) (- y 2.1))
  (ai3:ct (+ xa 16.5) (- y 4.5) 2.6 0 txt nil)
  (ai3:ct (- xb 3.5) (- y 4.5) 3.6 2 (strcat (rtos aterr 2 2) " m2") nil)
  (setq y (- y 9.0))
  (ai3:cl xa y xb y nil)
  ;; Encabezados
  (ai3:ct (/ (+ xa xm) 2.0) (- y 3.0) 2.2 1 "AREA CONSTRUIDA" nil)
  (ai3:ct (/ (+ xm xb) 2.0) (- y 3.0) 2.2 1 "AREA LIBRE" nil)
  (ai3:cl xm y xm 6.0 nil)
  (setq y (- y 6.0))
  (ai3:cl xa y xb y nil)
  ;; Niveles: un marco mas por cada nivel (hasta 3)
  (setq alto (/ (- y 16.0) (length nivs)) i 0)
  (foreach a nivs
    (setq m (- y (* alto (+ i 0.5))) j 0)
    (if (> i 0) (ai3:cl xa (+ m (/ alto 2.0)) xm (+ m (/ alto 2.0)) gris))
    (while (<= j (min i 2))
      (ai3:cr (+ xa 3.5 (* 0.7 j)) (- m (- 2.4 (* 0.7 j))) (- (+ xa 13.0) (* 0.7 j)) (+ m (- 2.4 (* 0.7 j))))
      (setq j (1+ j)))
    (setq j (* 0.7 (1- j)))
    (ai3:ch (+ xa 3.5 j) (- m (- 2.4 j)) (- (+ xa 13.0) j) (+ m (- 2.4 j)) 1.6 nil gris)
    (setq i (1+ i))
    (ai3:ct (+ xa 16.5) m 2.4 0 (ai3:ordinal i) nil)
    (ai3:ct (- xm 3.5) m 2.4 2 (strcat (rtos a 2 2) " m2") nil))
  ;; Areas libres: mitad verde (hoja 1) y mitad rayado rojo (copia AL)
  (setq alto (/ (- y 16.0) (max 1 (length areas))) i 0)
  (foreach a areas
    (setq m (- y (* alto (+ i 0.5))) txt (nth i nombres))
    (if (> i 0) (ai3:cl xm (+ m (/ alto 2.0)) xb (+ m (/ alto 2.0)) gris))
    (ai3:cf (+ xm 3.5) (- m 2.4) (+ xm 8.25) (+ m 2.4) verde)
    (ai3:ch (+ xm 8.25) (- m 2.4) (+ xm 13.0) (+ m 2.4) 1.4 T rojo)
    (ai3:cr (+ xm 3.5) (- m 2.4) (+ xm 13.0) (+ m 2.4))
    (ai3:ct (+ xm 16.5) m (ai3:cabe txt 2.4 34.0) 0 txt nil)
    (ai3:ct (- xb 3.5) m 2.4 2 (strcat (rtos a 2 2) " m2") nil)
    (setq i (1+ i)))
  (if (null areas) (ai3:ct (/ (+ xm xb) 2.0) (- y (/ alto 2.0)) 2.4 1 "SIN AREA LIBRE" nil))
  ;; Totales
  (ai3:cf xa 6.0 xm 16.0 claro)
  (ai3:cf xm 6.0 xb 16.0 verde)
  (foreach f (list (list xa xm "SUMATORIA DE TODOS LOS NIVELES" (apply '+ nivs))
                   (list xm xb "TOTAL DE AREA LIBRE" alib))
    (setq txt (strcat (rtos (cadddr f) 2 2) " m2"))
    (ai3:ct (- (cadr f) 3.5) 11.0 3.4 2 txt negro)
    (ai3:ct (+ (car f) 3.5) 11.0                           ; el titulo usa lo que deja libre el numero
            (ai3:cabe (caddr f) 2.4 (- (cadr f) (car f) 10.0 (* 3.4 0.72 (strlen txt))))
            0 (caddr f) negro))
  (ai3:cl xa 16.0 xb 16.0 nil)
  (ai3:poli (mapcar '(lambda (p) (list (+ sx (* k (car p))) (+ sy (* k (cadr p))) 0.0))
                   (list (list xa 6.0) (list xb 6.0) (list xb yt) (list xa yt)))
           "AL_MARCO" (* 0.4 k)))

;; ---------- PDF ----------
(defun ai3:pt2 (p / a)
  (setq p (trans (list (car p) (cadr p) 0.0) 0 2)
        a (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill a (list (car p) (cadr p)))
  (vlax-make-variant a))

(defun ai3:pdf (p1 p2 ruta / lay papel w h)
  (setq lay (vla-get-Layout ms))
  (vla-put-ConfigName lay "DWG To PDF.pc3")
  (vla-RefreshPlotDeviceInfo lay)
  (foreach n (vlax-safearray->list (vlax-variant-value (vla-GetCanonicalMediaNames lay)))
    (if (and (null papel)
             (wcmatch (strcase (vla-GetLocaleMediaName lay n))
                      (strcat "*" (strcase *ai3-papel*) "*")))
      (setq papel n)))
  (if (null papel)
    (progn
      (princ (strcat "\nNo encontre el papel " *ai3-papel*
                     " en DWG To PDF.pc3. El plano si quedo dibujado: sacalo con PLOT."))
      nil)
    (progn
      (vla-put-CanonicalMediaName lay papel)
      (vla-put-PaperUnits lay 1)                           ; milimetros
      (vla-GetPaperSize lay 'w 'h)
      (vla-put-PlotRotation lay (if (> w h) 1 0))          ; siempre vertical
      (vla-SetWindowToPlot lay (ai3:pt2 p1) (ai3:pt2 p2))
      (vla-put-PlotType lay 4)                             ; ventana
      (vla-put-UseStandardScale lay :vlax-false)
      (vla-SetCustomScale lay 1.0 k)                       ; 1 mm = k metros
      (vla-put-CenterPlot lay :vlax-true)
      (vl-catch-all-apply 'vla-put-StyleSheet (list lay *ai3-estilo*))
      (vla-put-PlotWithPlotStyles lay :vlax-true)
      (setvar "BACKGROUNDPLOT" 0)
      (= :vlax-true (vla-PlotToFile (vla-get-Plot doc) ruta)))))

(defun ai3:guardar (sx ruta / r)
  (setq r (vl-catch-all-apply 'ai3:pdf
            (list (list sx sy)
                  (list (+ sx (* k *ai3-ancho*)) (+ sy (* k *ai3-alto*)))
                  ruta)))
  (cond
    ((vl-catch-all-error-p r)
      (princ (strcat "\nEl plano quedo dibujado, pero fallo el PDF: "
                     (vl-catch-all-error-message r))))
    (r (princ (strcat "\nPDF guardado: " ruta)))
    (T (princ (strcat "\nNo se creo " ruta ". Puedes sacarlo con PLOT.")))))

;; ---------- COMANDO ----------
(defun c:AREASIRREGULARES3 (/ *error* doc ms viejos terr libres nombres l nom titulo niv nivs esc k
                          destilo aterr areas alib acon x1 y1 x2 y2 w h tablah margen
                          sx sx2 sy ruta tmp n i q mal terrec librec pide
                          lugnom lugal lugcon lugn)

  (defun *error* (msg)
    (foreach v viejos (setvar (car v) (cdr v)))
    (redraw)
    (if doc (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*ANULA*,*SALIR*")))
      (princ (strcat "\nError: " msg)))
    (princ))

  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        ms  (vla-get-ModelSpace doc)
        viejos (mapcar '(lambda (v) (cons v (getvar v)))
                       '("OSMODE" "CMDECHO" "BACKGROUNDPLOT" "CECOLOR" "CELTYPE" "CELWEIGHT"
                         "DIMZIN")))
  (vla-StartUndoMark doc)
  (setvar "CECOLOR" "BYLAYER")                             ; cada objeto toma el color de su capa
  (setvar "CELTYPE" "BYLAYER")
  (setvar "CELWEIGHT" -1)
  (setvar "DIMZIN" 0)                                      ; escribe 12.50 y no 12.5

  (cond
    ((= 0 (getvar "TILEMODE"))
      (princ "\nPasate a la pestana Model y vuelve a escribir AREASIRREGULARES3."))

    ;; 1. Terreno
    ((progn
       (setvar "OSMODE" 33)                                ; ENDpoint + INTersection
       (princ "\nToca las esquinas en orden, en la CARA EXTERNA del muro, no en el eje.")
       (null (setq terr (ai3:contorno
                          "\nTERRENO - primera esquina o [Seleccionar polilinea]: " ""))))
      (princ "\nNo se marco el terreno."))

    (T
      (setq terrec (ai3:recta terr))
      ;; 2. Areas libres. Cada una se revisa al marcarla, para no repetir todo.
      (setq pide T)
      (while pide
        (setq n (1+ (length libres))
              l (ai3:contorno
                  (strcat "\nAREA LIBRE " (itoa n)
                          " - primera esquina o [Seleccionar polilinea] <Enter = no hay mas>: ") ""))
        (cond
          ((null l) (setq pide nil))
          ((ai3:sesale (setq q (ai3:recta l)) terrec)
            (princ "\n  Esa area se sale del terreno. No se tomo en cuenta: marcala otra vez."))
          ((vl-some '(lambda (o) (ai3:encima q o)) librec)
            (princ "\n  Esa area esta encima de otra area libre. No se tomo en cuenta: marcala otra vez."))
          (T
            (setq nom (getstring T (strcat "\n  Nombre <AREA VERDE " (itoa n) ">: ")))
            (if (= nom "") (setq nom (strcat "AREA VERDE " (itoa n))))
            (setq libres  (append libres (list l))
                  librec  (append librec (list q))
                  nombres (append nombres (list (strcase nom)))))))

      ;; 3. Datos del plano
      (setq titulo (getstring T "\nTitulo <PLANTA DE AREAS - NIVEL 1>: "))
      (if (= titulo "") (setq titulo "PLANTA DE AREAS - NIVEL 1"))
      ;; 4. Calcular (todo sale de los valores a 2 decimales)
      (setq x1 (ai3:minx terrec) y1 (ai3:miny terrec)
            x2 (ai3:maxx terrec) y2 (ai3:maxy terrec)
            aterr (ai3:red (abs (ai3:areasig terr)))
            areas (mapcar '(lambda (a) (ai3:red (abs (ai3:areasig a)))) libres)
            alib  (apply '+ (cons 0.0 areas))
            acon  (- aterr alib))
      (if (< acon 0.01) (setq mal "Las areas libres ocupan todo el terreno."))

      (if mal
        (princ (strcat "\n" mal " Vuelve a escribir AREASIRREGULARES3 y revisa las esquinas."))
        (progn
          ;; 5. Area construida de cada nivel
          (princ (strcat "\nNivel 1: " (rtos acon 2 2) " m2 construidos."))
          (initget 6)
          (if (null (setq niv (getint "\nCuantos niveles tiene la construccion <1>: ")))
            (setq niv 1))
          (setq nivs (list acon) i 2)
          (while (<= i niv)
            (setq l (ai3:pidenivel i (last nivs)))
            (if (> l (+ aterr 0.005)) (princ "\n  Aviso: ese nivel es mas grande que el terreno."))
            (setq nivs (append nivs (list l)) i (1+ i)))

          ;; Escala: la primera donde cabe el plano
          (setq w (- x2 x1) h (- y2 y1)
                margen 44.0                                ; espacio para las cotas
                tablah (+ 46.0 (* 7.0 (max 2 niv (length libres))))
                tmp '(50 75 100 125 150 200 250 300 400 500 750 1000 1500 2000 2500 5000))
          (while (and (cdr tmp)
                      (or (> (+ (/ (* w 1000.0) (car tmp)) margen) *ai3-ancho*)
                          (> (+ (/ (* h 1000.0) (car tmp)) margen)
                             (- *ai3-alto* tablah 32.0))))
            (setq tmp (cdr tmp)))
          (setq n (max 100 (car tmp)))
          (initget 6)
          (if (null (setq esc (getint (strcat "\nEscala 1: <" (itoa n) ">: "))))
            (setq esc n))
          (if (< esc (car tmp))
            (progn (princ (strcat "\nA 1:" (itoa esc) " no cabe en la hoja. Uso 1:" (itoa n) "."))
                   (setq esc n)))
          (setq k (/ esc 1000.0))                          ; metros por cada mm de papel

          ;; 6. Lugar de la hoja nueva
          (setvar "OSMODE" 0)
          (setq q (getpoint "\nToca un lugar vacio para el plano nuevo <Enter = a la derecha de todo>: "))
          (if q
            (setq q (trans q 1 0) sx (car q) sy (cadr q))
            (setq sx (+ (car (getvar "EXTMAX")) (* 20.0 k)) sy y1))

          (ai3:capa "AL_LINDERO"    7 nil)                  ; blanco: se imprime negro
          (ai3:capa "AL_CONSTRUIDO" 8 11053224)             ; gris
          (ai3:capa "AL_LIBRE"      3 12116912)             ; verde claro
          (ai3:capa "AL_LIBRE_ROJO" 1 16711680)             ; rojo, tambien al imprimir
          (ai3:capa "AL_COTAS"      7 nil)
          (ai3:capa "AL_TEXTOS"     7 nil)
          (ai3:capa "AL_MARCO"      7 nil)
          (ai3:estilos)

          ;; 7. Buscar donde cabe cada rotulo
          (princ "\nAcomodando los textos...")
          (setq i -1
                lugnom (mapcar '(lambda (a) (setq i (1+ i))
                                  (ai3:lugar a nil (max 9 (strlen (nth i nombres))) 2
                                            (* *ai3-texto* k) 0.0))
                               librec)
                lugal  (mapcar '(lambda (a) (ai3:lugar a nil 2 1 (* 5.0 k) 0.0)) librec)
                lugcon (ai3:lugar terrec librec 15 2 (* *ai3-texto* k) (* 9.0 k))
                lugn   (ai3:lugar terrec librec 2 1 (* 10.0 k) (* 9.0 k)))

          ;; 8. Dibujar las dos hojas, una al lado de la otra
          (setq sx2 (+ sx (* k (+ *ai3-ancho* 20.0))))
          (ai3:hoja sx  nil terr libres x1 y1 x2 y2)
          (ai3:hoja sx2 T   terr libres x1 y1 x2 y2)

          (vla-ZoomWindow (vlax-get-acad-object)
            (vlax-3d-point (list sx sy 0.0))
            (vlax-3d-point (list (+ sx2 (* k *ai3-ancho*)) (+ sy (* k *ai3-alto*)) 0.0)))

          (princ (strcat "\nTerreno " (rtos aterr 2 2) " = construida " (rtos acon 2 2)
                         " + libre " (rtos alib 2 2) " m2"
                         "\nSumatoria de todos los niveles: " (rtos (apply '+ nivs) 2 2) " m2"))

          ;; 9. Los dos PDF
          (if (setq ruta (getfiled "Guardar el PDF (la copia AL se guarda al lado)"
                           (strcat (getvar "DWGPREFIX")
                                   (vl-filename-base (getvar "DWGNAME")) "_AREAS")
                           "pdf" 1))
            (progn
              (ai3:guardar sx ruta)
              (ai3:guardar sx2 (strcat (substr ruta 1 (- (strlen ruta) 4)) "_COPIA.pdf")))
            (princ "\nPlanos dibujados, sin PDF."))))))
  (*error* nil))

(princ "\nListo. Escribe AREASIRREGULARES3 para usarlo.")
(princ)
