;; AREASIRREGULARES.lsp
;; Plano de areas acotado para terrenos de CUALQUIER forma: lados inclinados,
;; 3, 4, 5 o mas esquinas, formas en L y lados curvos. Tambien sirve para rectangulos.
;; Hoja 1: terreno, area construida, areas libres, cotas y cuadro de areas.
;; Hoja 2: copia con AL en las areas libres (rayado rojo invertido) y #N en lo construido.
;; Dibujo en metros: 1 unidad = 1 m. No modifica el plano original.
;;
;; Uso: APPLOAD, cargar este archivo y escribir AREASIRREGULARES (en la pestana Model).
;; Cada area (terreno o area libre) se puede marcar de dos formas:
;;   a) tocando sus esquinas en orden, dando la vuelta, y Enter para terminar
;;      (si solo tocas 2 esquinas opuestas, hace un rectangulo). D = deshacer la ultima.
;;   b) escribiendo S y tocando una polilinea ya dibujada (necesario si hay curvas).
;; Las esquinas se tocan en la CARA EXTERNA de los muros, no en los ejes.
;; Lo que NO marques como area libre se cuenta como area construida.
;; Se puede tener cargado junto con AREASVERSION5: no se estorban.

(vl-load-com)

;; ---------- VALORES QUE PUEDES CAMBIAR (en mm sobre el papel) ----------
(setq *ai-papel*  "OFICIO"          ; texto que debe contener el nombre del papel
      *ai-ancho*  200.0             ; ancho del marco
      *ai-alto*   314.0             ; alto del marco
      *ai-texto*  2.5               ; altura de textos y cotas
      *ai-estilo* "monochrome.ctb"  ; tabla de plumillas
      *ai-tol*    0.02)             ; tolerancia en METROS para decir que dos lineas se tocan

;; ---------- GEOMETRIA ----------
;; Un contorno es una lista de esquinas (x y curva). curva = 0 si el lado que sale de
;; esa esquina es recto; si es arco, es el "bulge" de la polilinea.
(defun ai:minx (l) (apply 'min (mapcar 'car l)))
(defun ai:maxx (l) (apply 'max (mapcar 'car l)))
(defun ai:miny (l) (apply 'min (mapcar 'cadr l)))
(defun ai:maxy (l) (apply 'max (mapcar 'cadr l)))
(defun ai:red (n) (/ (fix (+ (* n 100.0) 0.5)) 100.0))     ; redondea a 2 decimales
(defun ai:xy (p) (list (car p) (cadr p)))
(defun ai:curvo (p) (> (abs (caddr p)) 1e-6))
(defun ai:sig (i l) (nth (rem (1+ i) (length l)) l))       ; esquina siguiente a la i
(defun ai:entre (a b f)                                    ; punto a una fraccion f de a-b
  (list (+ (car a) (* f (- (car b) (car a)))) (+ (cadr a) (* f (- (cadr b) (cadr a))))))
(defun ai:mover (l ox oy)
  (mapcar '(lambda (p) (append (list (+ (car p) ox) (+ (cadr p) oy)) (cddr p))) l))
(defun ai:ordena (l) (mapcar '(lambda (i) (nth i l)) (vl-sort-i l '<))) ; sin perder repetidos

(defun ai:arco (a b / c g m h)                             ; (centro radio angulo-con-signo)
  (setq g (caddr a)
        c (distance (ai:xy a) (ai:xy b))
        m (ai:entre a b 0.5)
        h (/ (- 1.0 (* g g)) (* 4.0 g)))
  (list (list (- (car m) (* h (- (cadr b) (cadr a))))
              (+ (cadr m) (* h (- (car b) (car a)))))
        (/ (* c (+ 1.0 (* g g))) (* 4.0 (abs g)))
        (* 4.0 (atan g))))

(defun ai:enarco (a b f / r)                               ; punto sobre el arco a-b
  (setq r (ai:arco a b))
  (ai:xy (polar (car r) (+ (angle (car r) (ai:xy a)) (* f (caddr r))) (cadr r))))

(defun ai:largo (a b / r)                                  ; largo del lado, recto o curvo
  (if (ai:curvo a)
    (progn (setq r (ai:arco a b)) (* (cadr r) (abs (caddr r))))
    (distance (ai:xy a) (ai:xy b))))

(defun ai:perim (l / i s)
  (setq i 0 s 0.0)
  (foreach p l (setq s (+ s (ai:largo p (ai:sig i l))) i (1+ i)))
  s)

(defun ai:areasig (l / s i b r)                            ; area exacta con signo
  (setq s 0.0 i 0)
  (foreach a l
    (setq b (ai:sig i l)
          s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a))))
          i (1+ i))
    (if (ai:curvo a)                                       ; segmento circular
      (setq r (ai:arco a b)
            s (+ s (* (cadr r) (cadr r) (- (caddr r) (sin (caddr r))))))))
  (/ s 2.0))

(defun ai:recta (l / r i j n b)                            ; cambia los arcos por tramos cortos
  (setq i 0)
  (foreach a l
    (setq r (cons (ai:xy a) r) b (ai:sig i l) i (1+ i))
    (if (ai:curvo a)
      (progn
        (setq n (1+ (fix (/ (abs (* 4.0 (atan (caddr a)))) 0.035))) j 1)
        (while (< j n)
          (setq r (cons (ai:enarco a b (/ (float j) n)) r) j (1+ j))))))
  (reverse r))

(defun ai:rectp (l)                                        ; rectangulo sin giro?
  (and (= 4 (length l))
       (not (vl-some 'ai:curvo l))
       (equal (abs (ai:areasig l))
              (* (- (ai:maxx l) (ai:minx l)) (- (ai:maxy l) (ai:miny l)))
              1e-4)))

(defun ai:dentro (p l / a r)                               ; punto dentro del contorno?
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

(defun ai:dseg (p a b / dx dy q f)                         ; distancia de un punto a un lado
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) q (+ (* dx dx) (* dy dy))
        f (if (> q 1e-12)
            (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) q)
            0.0)
        f (max 0.0 (min 1.0 f)))
  (distance (ai:xy p) (ai:entre a b f)))

(defun ai:dborde (p l / a d)                               ; distancia al borde del contorno
  (setq a (last l) d 1e99)
  (foreach b l (setq d (min d (ai:dseg p a b)) a b))
  d)

(defun ai:cruz (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr a))) (* (- (cadr b) (cadr a)) (- (car c) (car a)))))

(defun ai:cruzado (l / i j n a b c d r)                    ; el contorno se corta a si mismo?
  (setq n (length l) i 0)
  (while (and (not r) (< i (- n 2)))
    (setq a (nth i l) b (nth (1+ i) l) j (+ i 2))
    (while (and (not r) (< j n))
      (if (not (and (= i 0) (= j (1- n))))
        (progn
          (setq c (nth j l) d (ai:sig j l))
          (if (and (< (* (ai:cruz a b c) (ai:cruz a b d)) -1e-9)
                   (< (* (ai:cruz c d a) (ai:cruz c d b)) -1e-9))
            (setq r T))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  r)

(defun ai:muestras (l / a r i n)                           ; puntos repartidos en el borde
  (setq a (last l))
  (foreach b l
    (setq n (max 1 (min 40 (fix (/ (distance a b) 0.10)))) i 0)
    (while (< i n)
      (setq r (cons (ai:entre a b (/ (float i) n)) r) i (1+ i)))
    (setq a b))
  r)

(defun ai:sesale (a terr)                                  ; el area libre a sale del terreno?
  (or (vl-some '(lambda (p) (and (not (ai:dentro p terr)) (> (ai:dborde p terr) *ai-tol*)))
               (ai:muestras a))
      (vl-some '(lambda (p) (and (ai:dentro p a) (> (ai:dborde p a) *ai-tol*))) terr)))

(defun ai:encima (a b)                                     ; dos areas libres se enciman?
  (or (vl-some '(lambda (p) (and (ai:dentro p b) (> (ai:dborde p b) *ai-tol*)))
               (cons (cdr (ai:polo a nil 1.0 1.0 1e99)) (ai:muestras a)))
      (vl-some '(lambda (p) (and (ai:dentro p a) (> (ai:dborde p a) *ai-tol*)))
               (cons (cdr (ai:polo b nil 1.0 1.0 1e99)) (ai:muestras b)))))

;; ---------- LUGAR PARA LOS ROTULOS ----------
;; Busca el punto mas holgado dentro de terr y fuera de libres (contornos sin arcos).
;; fx, fy: proporcion del texto. basta: holgura suficiente; de los puntos que la
;; tienen se queda con el mas cercano al centro. Devuelve (holgura x y).
(defun ai:barre (x0 y0 dx dy n / i j p s q ls a pena)
  (setq i 0)
  (while (<= i n)
    (setq j 0)
    (while (<= j n)
      (setq p (list (+ x0 (* i dx)) (+ y0 (* j dy))))
      (if (and (ai:dentro p terr)
               (not (vl-some '(lambda (h) (ai:dentro p h)) libres)))
        (progn
          (setq s 1e99 ls bordes q (list (/ (car p) fx) (/ (cadr p) fy))
                pena (* 0.02 (distance p centro)))
          (while (and ls (> (- s pena) nota))
            (setq a (last (car ls)))
            (foreach b (car ls) (setq s (min s (ai:dseg q a b)) a b))
            (setq ls (cdr ls)))
          (if (> (- (min s basta) pena) (+ nota 1e-6))
            (setq mejor (cons s p) nota (- (min s basta) pena)))))
      (setq j (1+ j)))
    (setq i (1+ i))))

(defun ai:polo (terr libres fx fy basta / mejor nota centro bordes x0 y0 dx dy)
  (setq bordes (mapcar '(lambda (l) (mapcar '(lambda (p) (list (/ (car p) fx) (/ (cadr p) fy))) l))
                       (cons terr libres))
        x0 (ai:minx terr) y0 (ai:miny terr)
        dx (/ (- (ai:maxx terr) x0) 28.0)
        dy (/ (- (ai:maxy terr) y0) 28.0)
        centro (list (+ x0 (* 14.0 dx)) (+ y0 (* 14.0 dy)))
        nota -1e99
        mejor (cons 0.0 (ai:entre (car terr) (caddr terr) 0.5)))
  (ai:barre x0 y0 dx dy 28)
  (ai:barre (- (cadr mejor) dx) (- (caddr mejor) dy) (/ dx 5.0) (/ dy 5.0) 10)
  mejor)

;; Devuelve (x y altura giro) para un texto de "letras" x "lineas"; aire = espacio extra
(defun ai:lugar (terr libres letras lineas altmax aire / mh f a b ha hb basta)
  (setq mh (+ 0.8 (* 0.83 (1- lineas)))
        f  (max 1.0 (/ (+ (* 0.42 letras altmax) aire) (+ (* mh altmax) aire)))
        basta (* 1.42 (+ aire (* mh altmax)))
        a  (ai:polo terr libres f 1.0 basta)
        ha (/ (car a) (* 1.42 mh)))
  (cond
    ((and (> aire 0.0) (< (car a) basta))                  ; no hay tanto espacio: menos aire
      (ai:lugar terr libres letras lineas altmax (if (> aire (* 4.0 k)) (* 0.8 aire) 0.0)))
    (T
      (if (< ha altmax)                                    ; no cabe acostado: probar parado
        (setq b (ai:polo terr libres 1.0 f basta) hb (/ (car b) (* 1.42 mh))))
      (if (and b (> (min hb altmax) (* 1.3 ha)))
        (list (cadr b) (caddr b) (max (* 1.2 k) (min altmax hb)) (/ pi 2.0))
        (list (cadr a) (caddr a) (max (* 1.2 k) (min altmax ha)) 0.0)))))

;; ---------- PEDIR CONTORNOS ----------
(defun ai:limpia (l / r)                                   ; quita esquinas repetidas
  (foreach p l
    (if (and r (equal (ai:xy p) (ai:xy (car r)) 0.001)) (setq r (cdr r)))
    (setq r (cons p r)))
  (if (and (cdr r) (equal (ai:xy (car r)) (ai:xy (last r)) 0.001)) (setq r (cdr r)))
  (reverse r))

(defun ai:polilinea (/ s e d tipo l g inv cerrada v)       ; contorno de una polilinea dibujada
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
            (if (not (or cerrada (equal (ai:xy (car l)) (ai:xy (last l)) 0.001)))
              (princ "\n  Aviso: estaba abierta; se cierra con un lado recto."))
            (setq l (reverse l))
            (if inv                                        ; polilinea dibujada en espejo
              (setq l (mapcar '(lambda (q) (list (- (car q)) (cadr q) (- (caddr q)))) l))))))
      (if (/= 52 (getvar "ERRNO")) (princ "\n  No tocaste nada."))))
  l)

(defun ai:dibuja (l)                                       ; lineas guia mientras se marca
  (while (cdr l) (grdraw (car l) (cadr l) 1) (setq l (cdr l))))

(defun ai:esquinas (p / l a b q seguir)                    ; esquinas tocadas una por una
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
        (ai:dibuja l))
      (T (grdraw (car l) q 1) (setq l (cons q l)))))
  (redraw)
  (setq l (reverse l))
  (if (= 2 (length l))
    (setq a (car l) b (cadr l)
          l (list a (list (car b) (cadr a) 0.0) b (list (car a) (cadr b) 0.0))))
  (mapcar '(lambda (q) (setq q (trans q 1 0)) (list (car q) (cadr q) 0.0)) l))

(defun ai:contorno (msg / p l listo)
  (while (not listo)
    (initget "Seleccionar")
    (setq p (getpoint msg) l nil)
    (cond
      ((null p) (setq listo T))
      (T
        (setq l (if (= p "Seleccionar") (ai:polilinea) (ai:esquinas p)))
        (if l
          (progn
            (setq l (ai:limpia l))
            (cond
              ((or (< (length l) 2) (< (abs (ai:areasig l)) 0.001))
                (princ "\n  Faltan esquinas o el area es cero. Repite."))
              ((ai:cruzado (ai:recta l))
                (princ "\n  Los lados se cruzan. Toca las esquinas en orden, dando la vuelta. Repite."))
              (T (setq listo T)
                 (princ (strcat "\n  Area marcada: " (rtos (abs (ai:areasig l)) 2 2) " m2, "
                                (itoa (length l)) " lados."))))))))
  )
  l)

;; ---------- CREAR OBJETOS ----------
(defun ai:capa (nom col rgb)
  (if (not (tblsearch "LAYER" nom))
    (entmake
      (append
        (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord") (cons 2 nom) '(70 . 0) (cons 62 col))
        (if rgb (list (cons 420 rgb)))
        '((6 . "Continuous"))))))

(defun ai:estilos (/ c d)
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
            (cons 140 (* *ai-texto* k))                    ; altura del texto
            (cons 147 (* 0.8 k))                           ; espacio alrededor del texto
            '(144 . 1.0) '(73 . 0) '(74 . 0) '(77 . 1) '(78 . 0)
            '(172 . 1) '(271 . 2) '(277 . 2) '(278 . 46)   ; 2 decimales con punto
            (cons 340 (tblobjname "STYLE" "AL_ARIAL")))
            c (list '(0 . "DIMSTYLE") '(100 . "AcDbSymbolTableRecord")
                    '(100 . "AcDbDimStyleTableRecord") (cons 2 destilo) '(70 . 0)))
      (if (null (entmake (append c '((69 . 1)) d)))        ; 69 = fondo detras del numero
        (entmake (append c d))))))

(defun ai:poli (l capa ancho)                              ; respeta los lados curvos
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 capa)
            '(100 . "AcDbPolyline") (cons 90 (length l)) '(70 . 1) (cons 43 ancho))
      (apply 'append
        (mapcar '(lambda (p) (list (list 10 (car p) (cadr p)) (cons 42 (caddr p)))) l)))))

(defun ai:rect (x1 y1 x2 y2 capa)
  (ai:poli (list (list x1 y1 0.0) (list x2 y1 0.0) (list x2 y2 0.0) (list x1 y2 0.0)) capa 0.0))

(defun ai:lazo (ent / a)                                   ; borde para un rayado
  (setq a (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element a 0 (vlax-ename->vla-object ent))
  (vlax-make-variant a))

(defun ai:rayado (ent patron escala angulo capa / h)       ; angulo en radianes
  (setq h (vla-AddHatch ms 1 patron :vlax-true))
  (vla-AppendOuterLoop h (ai:lazo ent))
  (vla-put-Layer h capa)
  (if (/= patron "SOLID")
    (progn (vla-put-PatternScale h escala)
           (vla-put-PatternAngle h angulo)))
  (vla-Evaluate h))

;; Raya a 45 grados solo lo construido: terreno menos areas libres, de cualquier forma.
;; Son lineas dentro de un bloque, para que se seleccionen como un solo objeto.
(defun ai:construido (contornos / paso r l giro v vmax us a nom)
  (setq paso (* 3.175 k) r (sqrt 0.5)
        giro (mapcar '(lambda (c) (mapcar '(lambda (p) (list (* r (+ (car p) (cadr p)))
                                                            (* r (- (cadr p) (car p))))) c))
                     contornos)
        v    (+ (ai:miny (car giro)) (* 0.5 paso))
        vmax (ai:maxy (car giro)))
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
    (setq us (ai:ordena us))
    (while (cdr us)
      (if (> (- (cadr us) (car us)) *ai-tol*)
        (entmake
          (list '(0 . "LINE") '(8 . "AL_CONSTRUIDO")
                (list 10 (* r (- (car us) v)) (* r (+ (car us) v)) 0.0)
                (list 11 (* r (- (cadr us) v)) (* r (+ (cadr us) v)) 0.0))))
      (setq us (cddr us)))
    (setq v (+ v paso)))
  (if (setq nom (entmake '((0 . "ENDBLK") (8 . "0"))))
    (entmake (list '(0 . "INSERT") '(8 . "AL_CONSTRUIDO") (cons 2 nom) '(10 0.0 0.0 0.0)))))

;; just: 0 = izquierda, 1 = centro, 2 = derecha
(defun ai:texto (x y alto just txt)
  (entmake
    (list '(0 . "TEXT") '(8 . "AL_TEXTOS") '(7 . "AL_ARIAL")
          (list 10 x y 0.0) (list 11 x y 0.0) (cons 40 alto) (cons 1 txt)
          (cons 72 just) '(73 . 2))))

(defun ai:rotulo (p alto giro capa txt / m)                ; texto con fondo
  (setq m (vla-AddMText ms (vlax-3d-point (list (car p) (cadr p) 0.0)) 0.0 txt))
  (vla-put-Layer m capa)
  (vla-put-StyleName m "AL_ARIAL")
  (vla-put-Height m alto)
  (vla-put-AttachmentPoint m 5)                            ; centrado
  (vla-put-InsertionPoint m (vlax-3d-point (list (car p) (cadr p) 0.0)))
  (vla-put-Rotation m giro)
  (vl-catch-all-apply 'vla-put-BackgroundFill (list m :vlax-true)))

;; ---------- COTAS ----------
(defun ai:cota (p1 p2 pt / d)
  (if (> (distance p1 p2) *ai-tol*)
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
(defun ai:lado (a b signo dist / ang g)
  (setq ang (+ (angle (ai:xy a) (ai:xy b)) (if (> signo 0) (- (/ pi 2.0)) (/ pi 2.0))))
  (if (ai:curvo a)
    (progn                                                 ; curva: se escribe el largo del arco
      (setq g (angle (ai:xy a) (ai:xy b)))
      (if (and (> g (+ (/ pi 2.0) 0.01)) (<= g (+ (* 1.5 pi) 0.01))) (setq g (- g pi)))
      (ai:rotulo (polar (ai:enarco a b 0.5) ang dist) (* *ai-texto* k) g "AL_COTAS"
                 (strcat "ARCO " (rtos (ai:largo a b) 2 2))))
    (ai:cota (ai:xy a) (ai:xy b) (polar (ai:entre a b 0.5) ang dist))))

(defun ai:enborde (a b terrec)                             ; el lado a-b va sobre el lindero?
  (not (vl-some
         '(lambda (f)
            (> (ai:dborde (if (ai:curvo a) (ai:enarco a b f) (ai:entre a b f)) terrec) *ai-tol*))
         '(0.0 0.25 0.5 0.75 1.0))))

(defun ai:acotar (terr libres / i j s b ds ant hechas sl afuera op terrec c)
  ;; Linderos: tramos parciales donde llega un area libre, y la medida total
  (setq i 0 s (ai:areasig terr) terrec (ai:recta terr))
  (foreach a terr
    (setq b (ai:sig i terr) i (1+ i) ds nil)
    (if (ai:curvo a)
      (ai:lado a b s (* 6.0 k))
      (progn
        (foreach l libres
          (foreach p l
            (if (and (< (ai:dseg p a b) *ai-tol*)
                     (> (distance (ai:xy p) (ai:xy a)) (* 2.0 *ai-tol*))
                     (> (distance (ai:xy p) (ai:xy b)) (* 2.0 *ai-tol*)))
              (setq ds (cons (distance (ai:xy p) (ai:xy a)) ds)))))
        (if ds
          (progn
            (setq ant 0.0 c (distance (ai:xy a) (ai:xy b)))
            (foreach v (append (ai:ordena ds) (list c))
              (if (> (- v ant) *ai-tol*)
                (progn
                  (ai:lado (append (ai:entre a b (/ ant c)) '(0.0)) (ai:entre a b (/ v c))
                           s (* 8.0 k))
                  (setq ant v))))
            (ai:lado a b s (* 15.0 k)))
          (ai:lado a b s (* 8.0 k))))))
  ;; Lados interiores de las areas libres, sin repetir los compartidos
  (foreach l libres
    (setq sl (ai:areasig l) i 0 op nil)
    (foreach a l                                           ; lados que ya tienen cota de lindero
      (if (ai:enborde a (ai:sig i l) terrec) (setq op (cons i op)))
      (setq i (1+ i)))
    (setq i 0)
    (foreach a l
      (setq b (ai:sig i l) afuera (ai:enborde a b terrec))
      (cond
        ((and afuera (ai:curvo a))                         ; parte de un lindero curvo
          (if (not (vl-some '(lambda (q) (equal (ai:largo a b) q 0.02))
                            (mapcar '(lambda (p) (setq j (vl-position p terr))
                                       (if (ai:curvo p) (ai:largo p (ai:sig j terr)) -1.0))
                                    terr)))
            (ai:lado a b sl (* -5.0 k))))
        (afuera)
        ((vl-some '(lambda (h)
                     (or (and (equal (ai:xy a) (car h) 0.02) (equal (ai:xy b) (cadr h) 0.02))
                         (and (equal (ai:xy b) (car h) 0.02) (equal (ai:xy a) (cadr h) 0.02))))
                  hechas)
          (setq op (cons i op)))
        ((and (ai:rectp l) (member (rem (+ i 2) 4) op)))   ; el lado opuesto ya tiene cota
        (T                                                 ; hacia afuera, salvo que ahi haya
           (setq c (polar (if (ai:curvo a) (ai:enarco a b 0.5) (ai:entre a b 0.5)) ; otra area libre mas chica
                          (+ (angle (ai:xy a) (ai:xy b)) (if (> sl 0) (- (/ pi 2.0)) (/ pi 2.0)))
                          k))
           (ai:lado a b sl
             (if (vl-some '(lambda (o) (and (< (abs (ai:areasig o)) (abs sl))
                                            (ai:dentro c (ai:recta o))))
                          libres)
               (* -5.0 k)
               (* 5.0 k)))
           (setq hechas (cons (list (ai:xy a) (ai:xy b)) hechas) op (cons i op))))
      (setq i (1+ i)))))

;; ---------- UNA HOJA COMPLETA ----------
;; copia = nil: verde, nombres, m2 y cuadro de areas
;; copia = T  : rayado rojo invertido con AL, y #N en lo construido
(defun ai:hoja (sx copia terr libres x1 y1 x2 y2 / ox oy i y tmp filas)
  ;; Mover las esquinas a la hoja
  (setq ox (- (+ sx (* k (/ *ai-ancho* 2.0))) (/ (+ x1 x2) 2.0))
        oy (- (+ sy (* k (/ (+ *ai-alto* tablah 32.0) 2.0))) (/ (+ y1 y2) 2.0))
        terr   (ai:mover terr ox oy)
        libres (mapcar '(lambda (l) (ai:mover l ox oy)) libres))

  ;; Marco, lo construido, areas libres y lindero
  (ai:rect sx sy (+ sx (* k *ai-ancho*)) (+ sy (* k *ai-alto*)) "AL_MARCO")
  (ai:construido (mapcar 'ai:recta (cons terr libres)))
  (foreach a libres
    (setq tmp (ai:poli a (if copia "AL_LIBRE_ROJO" "AL_LIBRE") 0.0))
    (if copia
      (ai:rayado tmp "ANSI31" k (/ pi 2.0) "AL_LIBRE_ROJO")
      (ai:rayado tmp "SOLID" 1.0 0.0 "AL_LIBRE"))
    (ai:poli a "AL_TEXTOS" (* 0.3 k)))
  (ai:poli terr "AL_LINDERO" (* 0.5 k))

  (ai:acotar terr libres)

  ;; Rotulos
  (setq i 0)
  (foreach p (if copia lugal lugnom)
    (ai:rotulo (list (+ (car p) ox) (+ (cadr p) oy)) (caddr p) (cadddr p) "AL_TEXTOS"
               (if copia "AL" (strcat (nth i nombres) "\\P" (rtos (nth i areas) 2 2) " m2")))
    (setq i (1+ i)))
  (setq tmp (if copia lugn lugcon))
  (ai:rotulo (list (+ (car tmp) ox) (+ (cadr tmp) oy)) (caddr tmp) (cadddr tmp) "AL_TEXTOS"
             (if copia "#N" (strcat "AREA CONSTRUIDA\\P" (rtos acon 2 2) " m2")))

  ;; Titulo
  (setq y (+ sy (* k (+ tablah 22.0))) tmp (+ sx (* k *ai-ancho* 0.5)))
  (ai:texto tmp y (* 5.0 k) 1 (strcase titulo))
  (ai:texto tmp (- y (* 7.0 k)) (* 3.0 k) 1 (strcat "ESC: 1 : " (itoa esc)))

  ;; Cuadro de areas
  (if (not copia)
    (progn
      (setq filas (list (list "CUADRO DE AREAS" "")
                        (list "TERRENO" (strcat (rtos aterr 2 2) " m2"))
                        (list "PERIMETRO DEL TERRENO" (strcat (rtos (ai:perim terr) 2 2) " m")))
            i 0)
      (foreach a libres
        (setq filas
          (append filas
            (list (list
              (strcat (nth i nombres)
                (if (ai:rectp a)
                  (strcat "  (" (rtos (- (ai:maxx a) (ai:minx a)) 2 2)
                          " x " (rtos (- (ai:maxy a) (ai:miny a)) 2 2) ")")
                  "  (IRREGULAR)"))
              (strcat (rtos (nth i areas) 2 2) " m2"))))
          i (1+ i)))
      (setq filas
        (append filas
          (list
            (list "TOTAL AREA LIBRE"
                  (strcat (rtos alib 2 2) " m2  (" (rtos (/ (* 100.0 alib) aterr) 2 1) "%)"))
            (list "AREA CONSTRUIDA POR NIVEL"
                  (strcat (rtos acon 2 2) " m2  (" (rtos (/ (* 100.0 acon) aterr) 2 1) "%)"))
            (list (strcat "TOTAL CONSTRUCCION  (" (itoa niv)
                          (if (= niv 1) " NIVEL)" " NIVELES)"))
                  (strcat (rtos (* niv acon) 2 2) " m2")))))
      (setq y (+ sy (* k (+ 6.0 (* 6.0 (length filas))))))
      (foreach f filas
        (ai:rect (- tmp (* k 70.0)) (- y (* k 6.0)) (+ tmp (* k 70.0)) y "AL_MARCO")
        (if (= "" (cadr f))
          (ai:texto tmp (- y (* k 3.0)) (* 2.8 k) 1 (car f))
          (progn
            (ai:texto (- tmp (* k 67.0)) (- y (* k 3.0)) (* 2.3 k) 0 (car f))
            (ai:texto (+ tmp (* k 67.0)) (- y (* k 3.0)) (* 2.3 k) 2 (cadr f))))
        (setq y (- y (* k 6.0)))))))

;; ---------- PDF ----------
(defun ai:pt2 (p / a)
  (setq p (trans (list (car p) (cadr p) 0.0) 0 2)
        a (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill a (list (car p) (cadr p)))
  (vlax-make-variant a))

(defun ai:pdf (p1 p2 ruta / lay papel w h)
  (setq lay (vla-get-Layout ms))
  (vla-put-ConfigName lay "DWG To PDF.pc3")
  (vla-RefreshPlotDeviceInfo lay)
  (foreach n (vlax-safearray->list (vlax-variant-value (vla-GetCanonicalMediaNames lay)))
    (if (and (null papel)
             (wcmatch (strcase (vla-GetLocaleMediaName lay n))
                      (strcat "*" (strcase *ai-papel*) "*")))
      (setq papel n)))
  (if (null papel)
    (progn
      (princ (strcat "\nNo encontre el papel " *ai-papel*
                     " en DWG To PDF.pc3. El plano si quedo dibujado: sacalo con PLOT."))
      nil)
    (progn
      (vla-put-CanonicalMediaName lay papel)
      (vla-put-PaperUnits lay 1)                           ; milimetros
      (vla-GetPaperSize lay 'w 'h)
      (vla-put-PlotRotation lay (if (> w h) 1 0))          ; siempre vertical
      (vla-SetWindowToPlot lay (ai:pt2 p1) (ai:pt2 p2))
      (vla-put-PlotType lay 4)                             ; ventana
      (vla-put-UseStandardScale lay :vlax-false)
      (vla-SetCustomScale lay 1.0 k)                       ; 1 mm = k metros
      (vla-put-CenterPlot lay :vlax-true)
      (vl-catch-all-apply 'vla-put-StyleSheet (list lay *ai-estilo*))
      (vla-put-PlotWithPlotStyles lay :vlax-true)
      (setvar "BACKGROUNDPLOT" 0)
      (= :vlax-true (vla-PlotToFile (vla-get-Plot doc) ruta)))))

(defun ai:guardar (sx ruta / r)
  (setq r (vl-catch-all-apply 'ai:pdf
            (list (list sx sy)
                  (list (+ sx (* k *ai-ancho*)) (+ sy (* k *ai-alto*)))
                  ruta)))
  (cond
    ((vl-catch-all-error-p r)
      (princ (strcat "\nEl plano quedo dibujado, pero fallo el PDF: "
                     (vl-catch-all-error-message r))))
    (r (princ (strcat "\nPDF guardado: " ruta)))
    (T (princ (strcat "\nNo se creo " ruta ". Puedes sacarlo con PLOT.")))))

;; ---------- COMANDO ----------
(defun c:AREASIRREGULARES (/ *error* doc ms viejos terr libres nombres l nom titulo niv esc k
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
      (princ "\nPasate a la pestana Model y vuelve a escribir AREASIRREGULARES."))

    ;; 1. Terreno
    ((progn
       (setvar "OSMODE" 33)                                ; ENDpoint + INTersection
       (princ "\nToca las esquinas en orden, en la CARA EXTERNA del muro, no en el eje.")
       (null (setq terr (ai:contorno
                          "\nTERRENO - primera esquina o [Seleccionar polilinea]: "))))
      (princ "\nNo se marco el terreno."))

    (T
      (setq terrec (ai:recta terr))
      ;; 2. Areas libres. Cada una se revisa al marcarla, para no repetir todo.
      (setq pide T)
      (while pide
        (setq n (1+ (length libres))
              l (ai:contorno
                  (strcat "\nAREA LIBRE " (itoa n)
                          " - primera esquina o [Seleccionar polilinea] <Enter = no hay mas>: ")))
        (cond
          ((null l) (setq pide nil))
          ((ai:sesale (setq q (ai:recta l)) terrec)
            (princ "\n  Esa area se sale del terreno. No se tomo en cuenta: marcala otra vez."))
          ((vl-some '(lambda (o) (ai:encima q o)) librec)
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
      (initget 6)
      (if (null (setq niv (getint "\nCuantos niveles tienen estas mismas areas <1>: ")))
        (setq niv 1))

      ;; 4. Calcular (todo sale de los valores a 2 decimales)
      (setq x1 (ai:minx terrec) y1 (ai:miny terrec)
            x2 (ai:maxx terrec) y2 (ai:maxy terrec)
            aterr (ai:red (abs (ai:areasig terr)))
            areas (mapcar '(lambda (a) (ai:red (abs (ai:areasig a)))) libres)
            alib  (apply '+ (cons 0.0 areas))
            acon  (- aterr alib))
      (if (< acon 0.01) (setq mal "Las areas libres ocupan todo el terreno."))

      (if mal
        (princ (strcat "\n" mal " Vuelve a escribir AREASIRREGULARES y revisa las esquinas."))
        (progn
          ;; 5. Escala: la primera donde cabe el plano
          (setq w (- x2 x1) h (- y2 y1)
                margen 44.0                                ; espacio para las cotas
                tablah (* 6.0 (+ 7 (length libres)))
                tmp '(50 75 100 125 150 200 250 300 400 500 750 1000 1500 2000 2500 5000))
          (while (and (cdr tmp)
                      (or (> (+ (/ (* w 1000.0) (car tmp)) margen) *ai-ancho*)
                          (> (+ (/ (* h 1000.0) (car tmp)) margen)
                             (- *ai-alto* tablah 32.0))))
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

          (ai:capa "AL_LINDERO"    7 nil)                  ; blanco: se imprime negro
          (ai:capa "AL_CONSTRUIDO" 8 11053224)             ; gris
          (ai:capa "AL_LIBRE"      3 12116912)             ; verde claro
          (ai:capa "AL_LIBRE_ROJO" 1 16711680)             ; rojo, tambien al imprimir
          (ai:capa "AL_COTAS"      7 nil)
          (ai:capa "AL_TEXTOS"     7 nil)
          (ai:capa "AL_MARCO"      7 nil)
          (ai:estilos)

          ;; 7. Buscar donde cabe cada rotulo
          (princ "\nAcomodando los textos...")
          (setq i -1
                lugnom (mapcar '(lambda (a) (setq i (1+ i))
                                  (ai:lugar a nil (max 9 (strlen (nth i nombres))) 2
                                            (* *ai-texto* k) 0.0))
                               librec)
                lugal  (mapcar '(lambda (a) (ai:lugar a nil 2 1 (* 5.0 k) 0.0)) librec)
                lugcon (ai:lugar terrec librec 15 2 (* *ai-texto* k) (* 9.0 k))
                lugn   (ai:lugar terrec librec 2 1 (* 10.0 k) (* 9.0 k)))

          ;; 8. Dibujar las dos hojas, una al lado de la otra
          (setq sx2 (+ sx (* k (+ *ai-ancho* 20.0))))
          (ai:hoja sx  nil terr libres x1 y1 x2 y2)
          (ai:hoja sx2 T   terr libres x1 y1 x2 y2)

          (vla-ZoomWindow (vlax-get-acad-object)
            (vlax-3d-point (list sx sy 0.0))
            (vlax-3d-point (list (+ sx2 (* k *ai-ancho*)) (+ sy (* k *ai-alto*)) 0.0)))

          (princ (strcat "\nTerreno " (rtos aterr 2 2) " = construida " (rtos acon 2 2)
                         " + libre " (rtos alib 2 2) " m2"))

          ;; 9. Los dos PDF
          (if (setq ruta (getfiled "Guardar el PDF (la copia AL se guarda al lado)"
                           (strcat (getvar "DWGPREFIX")
                                   (vl-filename-base (getvar "DWGNAME")) "_AREAS")
                           "pdf" 1))
            (progn
              (ai:guardar sx ruta)
              (ai:guardar sx2 (strcat (substr ruta 1 (- (strlen ruta) 4)) "_COPIA.pdf")))
            (princ "\nPlanos dibujados, sin PDF."))))))
  (*error* nil))

(princ "\nListo. Escribe AREASIRREGULARES para usarlo.")
(princ)
