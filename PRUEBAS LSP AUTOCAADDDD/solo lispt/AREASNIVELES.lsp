;; AREASNIVELES.lsp   (viene de AREASIRREGULARES3; el mismo archivo sirve en Windows y en Mac)
;; Plano de areas de una construccion de 1, 2, 3 o mas niveles en el MISMO terreno, en una hoja:
;;   PLANO DE AREAS:   nivel 1 rayado, areas libres en verde y los demas niveles encimados,
;;                     cada uno con un marco mas. Nombres, m2 y cotas.
;;   PLANO DE NIVELES: lo mismo con AL en las areas libres (rojo) y 1N, 2N, 3N.
;;   RESUMEN DE AREAS: terreno, m2 de cada nivel, areas libres y totales.
;; Terrenos y areas de cualquier forma: rectangulos, lados inclinados, en L y con curvas.
;; Dibujo en metros: 1 unidad = 1 m. No modifica las lineas del plano original.
;;
;; Uso: APPLOAD, cargar este archivo y escribir AREASNIVELES (en la pestana Model).
;;   1. Marca el terreno (una sola vez).
;;   2. Marca las AREAS LIBRES del nivel 1. Lo demas se cuenta como construido.
;;   3. Di cuantos niveles son. En el 2, 3... marca solo LO CONSTRUIDO.
;; Cada area se puede marcar de dos formas:
;;   a) tocando sus esquinas en orden, dando la vuelta, y Enter para terminar
;;      (si solo tocas 2 esquinas opuestas, hace un rectangulo). D = deshacer la ultima.
;;   b) escribiendo S y tocando una polilinea ya dibujada (necesario si hay curvas).
;; Las esquinas se tocan en la CARA EXTERNA de los muros, no en los ejes.
;; Si las plantas estan una al lado de la otra, se toca una esquina comun en cada una y
;; el programa las encima. Todas deben tener el mismo giro y el mismo tamano.
;; Lo marcado se conserva mientras el dibujo siga abierto: al repetir, elige Continuar.
;;
;; PDF EN MAC (una vez por dibujo): en Model abre PAGESETUP, edita *Model*, elige DWG To PDF.pc3
;; y tu papel OFICIO (Manage Custom Sizes, 216 x 330 mm, margenes 0). Si no, intenta con A3.

(if (wcmatch (strcase (getvar "PLATFORM")) "*WINDOWS*") (vl-load-com))

;; ---------- VALORES QUE PUEDES CAMBIAR (en mm sobre el papel) ----------
(setq *ai4-papel*  "OFICIO"          ; Windows: texto que debe contener el nombre del papel
      *ai4-pdf*    "DWG To PDF.pc3"  ; Mac: impresora de PDF si Model no tiene una configurada
      *ai4-papelmac* "ISO full bleed A3 (297.00 x 420.00 MM)" ; Mac: papel si Model no tiene uno
      *ai4-ancho*  200.0             ; lado corto del marco
      *ai4-alto*   314.0             ; lado largo del marco
      *ai4-texto*  2.5               ; altura de textos y cotas
      *ai4-titulo1* "PLANO DE AREAS"
      *ai4-titulo2* "PLANO DE NIVELES"
      *ai4-estilo* "monochrome.ctb"  ; tabla de plumillas
      *ai4-tol*    0.02)             ; tolerancia en METROS para decir que dos lineas se tocan

;; ---------- UTILIDADES ----------
(defun ai4:alguno (f% l% / r%)                              ; primer resultado que no sea nil
  (while (and l% (not r%))
    (setq r% (apply f% (list (car l%))) l% (cdr l%)))
  r%)

(defun ai4:ordena (l / r antes)                             ; menor a mayor, sin perder repetidos
  (foreach x l
    (setq antes nil)
    (while (and r (< (car r) x)) (setq antes (cons (car r) antes) r (cdr r)))
    (setq r (cons x r))
    (foreach y antes (setq r (cons y r))))
  r)

(defun ai4:sinext (n)                                       ; quita la extension de 3 letras
  (if (and (> (strlen n) 4) (= "." (substr n (- (strlen n) 3) 1)))
    (substr n 1 (- (strlen n) 4))
    n))

;; ---------- GEOMETRIA ----------
;; Un contorno es una lista de esquinas (x y curva). curva = 0 si el lado que sale de
;; esa esquina es recto; si es arco, es el "bulge" de la polilinea.
(defun ai4:minx (l) (apply 'min (mapcar 'car l)))

(defun ai4:maxx (l) (apply 'max (mapcar 'car l)))

(defun ai4:miny (l) (apply 'min (mapcar 'cadr l)))

(defun ai4:maxy (l) (apply 'max (mapcar 'cadr l)))

(defun ai4:red (n) (/ (fix (+ (* n 100.0) 0.5)) 100.0))     ; redondea a 2 decimales

(defun ai4:xy (p) (list (car p) (cadr p)))

(defun ai4:curvo (p) (and (caddr p) (> (abs (caddr p)) 1e-6)))

(defun ai4:sig (i l) (nth (rem (1+ i) (length l)) l))       ; esquina siguiente a la i

(defun ai4:entre (a b f)                                    ; punto a una fraccion f de a-b
  (list (+ (car a) (* f (- (car b) (car a)))) (+ (cadr a) (* f (- (cadr b) (cadr a))))))

(defun ai4:mover (l ox oy)
  (mapcar '(lambda (p) (append (list (+ (car p) ox) (+ (cadr p) oy)) (cddr p))) l))

(defun ai4:arco (a b / c g m h)                             ; (centro radio angulo-con-signo)
  (setq g (caddr a)
        c (distance (ai4:xy a) (ai4:xy b))
        m (ai4:entre a b 0.5)
        h (/ (- 1.0 (* g g)) (* 4.0 g)))
  (list (list (- (car m) (* h (- (cadr b) (cadr a))))
              (+ (cadr m) (* h (- (car b) (car a)))))
        (/ (* c (+ 1.0 (* g g))) (* 4.0 (abs g)))
        (* 4.0 (atan g))))

(defun ai4:enarco (a b f / r)                               ; punto sobre el arco a-b
  (setq r (ai4:arco a b))
  (ai4:xy (polar (car r) (+ (angle (car r) (ai4:xy a)) (* f (caddr r))) (cadr r))))

(defun ai4:largo (a b / r)                                  ; largo del lado, recto o curvo
  (if (ai4:curvo a)
    (progn (setq r (ai4:arco a b)) (* (cadr r) (abs (caddr r))))
    (distance (ai4:xy a) (ai4:xy b))))

(defun ai4:perim (l / i s)
  (setq i 0 s 0.0)
  (foreach p l (setq s (+ s (ai4:largo p (ai4:sig i l))) i (1+ i)))
  s)

(defun ai4:areasig (l / s i b r)                            ; area exacta con signo
  (setq s 0.0 i 0)
  (foreach a l
    (setq b (ai4:sig i l)
          s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a))))
          i (1+ i))
    (if (ai4:curvo a)                                       ; segmento circular
      (setq r (ai4:arco a b)
            s (+ s (* (cadr r) (cadr r) (- (caddr r) (sin (caddr r))))))))
  (/ s 2.0))

(defun ai4:recta (l / r i j n b)                            ; cambia los arcos por tramos cortos
  (setq i 0)
  (foreach a l
    (setq r (cons (ai4:xy a) r) b (ai4:sig i l) i (1+ i))
    (if (ai4:curvo a)
      (progn
        (setq n (1+ (fix (/ (abs (* 4.0 (atan (caddr a)))) 0.035))) j 1)
        (while (< j n)
          (setq r (cons (ai4:enarco a b (/ (float j) n)) r) j (1+ j))))))
  (reverse r))

(defun ai4:rectp (l)                                        ; rectangulo sin giro?
  (and (= 4 (length l))
       (not (ai4:alguno 'ai4:curvo l))
       (equal (abs (ai4:areasig l))
              (* (- (ai4:maxx l) (ai4:minx l)) (- (ai4:maxy l) (ai4:miny l)))
              1e-4)))

(defun ai4:dentro (p l / a r)                               ; punto dentro del contorno?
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

(defun ai4:dseg (p a b / dx dy q f)                         ; distancia de un punto a un lado
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a)) q (+ (* dx dx) (* dy dy))
        f (if (> q 1e-12)
            (/ (+ (* (- (car p) (car a)) dx) (* (- (cadr p) (cadr a)) dy)) q)
            0.0)
        f (max 0.0 (min 1.0 f)))
  (distance (ai4:xy p) (ai4:entre a b f)))

(defun ai4:dborde (p l / a d)                               ; distancia al borde del contorno
  (setq a (last l) d 1e99)
  (foreach b l (setq d (min d (ai4:dseg p a b)) a b))
  d)

(defun ai4:cruz (a b c)
  (- (* (- (car b) (car a)) (- (cadr c) (cadr a))) (* (- (cadr b) (cadr a)) (- (car c) (car a)))))

(defun ai4:cruzado (l / i j n a b c d r)                    ; el contorno se corta a si mismo?
  (setq n (length l) i 0)
  (while (and (not r) (< i (- n 2)))
    (setq a (nth i l) b (nth (1+ i) l) j (+ i 2))
    (while (and (not r) (< j n))
      (if (not (and (= i 0) (= j (1- n))))
        (progn
          (setq c (nth j l) d (ai4:sig j l))
          (if (and (< (* (ai4:cruz a b c) (ai4:cruz a b d)) -1e-9)
                   (< (* (ai4:cruz c d a) (ai4:cruz c d b)) -1e-9))
            (setq r T))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  r)

(defun ai4:muestras (l / a r i n)                           ; puntos repartidos en el borde
  (setq a (last l))
  (foreach b l
    (setq n (max 1 (min 40 (fix (/ (distance a b) 0.10)))) i 0)
    (while (< i n)
      (setq r (cons (ai4:entre a b (/ (float i) n)) r) i (1+ i)))
    (setq a b))
  r)

(defun ai4:sesale (a terr)                                  ; el area libre a sale del terreno?
  (or (ai4:alguno '(lambda (p) (and (not (ai4:dentro p terr)) (> (ai4:dborde p terr) *ai4-tol*)))
               (ai4:muestras a))
      (ai4:alguno '(lambda (p) (and (ai4:dentro p a) (> (ai4:dborde p a) *ai4-tol*))) terr)))

(defun ai4:encima (a b)                                     ; dos areas libres se enciman?
  (or (ai4:alguno '(lambda (p) (and (ai4:dentro p b) (> (ai4:dborde p b) *ai4-tol*)))
               (cons (cdr (ai4:polo a nil 1.0 1.0 1e99)) (ai4:muestras a)))
      (ai4:alguno '(lambda (p) (and (ai4:dentro p a) (> (ai4:dborde p a) *ai4-tol*)))
               (cons (cdr (ai4:polo b nil 1.0 1.0 1e99)) (ai4:muestras b)))))

;; ---------- RESTAR UN CONTORNO DE OTRO ----------
;; Una zona es una lista de contornos sin arcos; la zona queda siempre a la IZQUIERDA de
;; cada lado (los de afuera giran al reves del reloj; los huecos, como el reloj).
(defun ai4:giro (l) (if (< (ai4:areasig l) 0.0) (reverse l) l))

(defun ai4:enzona (p z / r)                                 ; punto dentro de la zona?
  (foreach c z (if (ai4:dentro p c) (setq r (not r))))
  r)

(defun ai4:bordez (p z) (apply 'min (cons 1e99 (mapcar '(lambda (c) (ai4:dborde p c)) z))))

(defun ai4:corta (a b z / ts e den q r v)                   ; puntos que parten el lado a-b donde toca a z
  (setq v (distance a b))
  (foreach c z
    (setq e (last c))
    (foreach f c
      (setq den (- (* (- (car b) (car a)) (- (cadr f) (cadr e)))
                   (* (- (cadr b) (cadr a)) (- (car f) (car e)))))
      (if (> (abs den) 1e-9)
        (progn
          (setq q (/ (- (* (- (car e) (car a)) (- (cadr f) (cadr e)))
                        (* (- (cadr e) (cadr a)) (- (car f) (car e)))) den))
          (if (and (> q 0.0) (< q 1.0) (< (ai4:dseg (ai4:entre a b q) e f) 0.003))
            (setq ts (cons q ts)))))
      (if (< (ai4:dseg e a b) 0.003) (setq ts (cons (/ (distance a e) v) ts)))
      (setq e f)))
  (setq r (list a) q 0.0)
  (foreach x (ai4:ordena ts)
    (if (and (> (* v (- x q)) 0.003) (> (* v (- 1.0 x)) 0.003))
      (setq r (cons (ai4:entre a b x) r) q x)))
  (reverse (cons b r)))

(defun ai4:contra (p q z / m d e r)                         ; el lado de z que pasa por p-q va al reves?
  (setq m (ai4:entre p q 0.5) d 1e99)
  (foreach c z
    (setq e (last c))
    (foreach f c
      (if (< (ai4:dseg m e f) d)
        (setq d (ai4:dseg m e f)
              r (< (+ (* (- (car q) (car p)) (- (car f) (car e)))
                      (* (- (cadr q) (cadr p)) (- (cadr f) (cadr e)))) 0.0)))
      (setq e f)))
  r)

(defun ai4:resta (za zb / ps a l m)                         ; zona za menos zona zb
  (foreach c za
    (setq a (last c))
    (foreach b c
      (setq l (ai4:corta a b zb))
      (while (cdr l)
        (setq m (ai4:entre (car l) (cadr l) 0.5))
        (if (if (> (ai4:bordez m zb) 0.003)
              (not (ai4:enzona m zb))
              (ai4:contra (car l) (cadr l) zb))
          (setq ps (cons (list (car l) (cadr l)) ps)))
        (setq l (cdr l)))
      (setq a b)))
  (foreach c zb
    (setq a (last c))
    (foreach b c
      (setq l (ai4:corta a b za))
      (while (cdr l)
        (setq m (ai4:entre (car l) (cadr l) 0.5))
        (if (and (> (ai4:bordez m za) 0.003) (ai4:enzona m za))
          (setq ps (cons (list (cadr l) (car l)) ps)))
        (setq l (cdr l)))
      (setq a b)))
  (ai4:une ps))

(defun ai4:une (ps / r l ini fin s resto)                   ; junta los tramos en contornos cerrados
  (while ps
    (setq ini (caar ps) fin (cadar ps) l (list ini) ps (cdr ps))
    (while (and fin (not (equal ini fin 0.008)))
      (setq s nil resto nil)
      (foreach x ps
        (if (and (null s) (equal (car x) fin 0.008)) (setq s x) (setq resto (cons x resto))))
      (setq ps resto l (cons fin l) fin (cadr s)))
    (setq l (ai4:enlinea (reverse l)))
    (if (and fin (> (length l) 2) (> (abs (ai4:areasig l)) 0.02)) (setq r (cons l r))))
  r)

(defun ai4:enlinea (l / r a i b)                            ; quita esquinas que estan sobre un lado recto
  (setq a (last l) i 0)
  (foreach p l
    (setq b (ai4:sig i l) i (1+ i))
    (if (> (ai4:dseg p a b) 0.001) (setq r (cons p r) a p)))
  (reverse r))

;; Lo que se ve de cada nivel: su zona menos la de los niveles de arriba.
;; Devuelve una lista por nivel (del 2 en adelante) con una zona por cada parte.
(defun ai4:visibles (/ r arriba vis)
  (foreach piso (reverse pisos)
    (setq vis nil)
    (foreach z (cadr piso)
      (foreach o arriba (setq z (ai4:resta z o)))
      (if z (setq vis (cons z vis))))
    (setq r (cons vis r) arriba (append (cadr piso) arriba)))
  r)

;; ---------- MARCOS DE LOS NIVELES ----------
(defun ai4:meter (l d z / r a u v n i q ok e)               ; contorno l corrido d hacia adentro; nil si no cabe
  (setq a (last l) i 0 ok T)
  (foreach p l
    (setq q (ai4:sig i l) i (1+ i)
          u (angle a p) v (angle p q)
          n (+ 1.0 (cos (- v u))))
    (if (< n 0.05)
      (setq ok nil)
      (setq r (cons (list (- (car p) (* d (/ (+ (sin u) (sin v)) n)))
                          (+ (cadr p) (* d (/ (+ (cos u) (cos v)) n)))) r)))
    (setq a p))
  (setq r (reverse r))
  (if ok (foreach p r (if (or (not (ai4:enzona p z)) (< (ai4:bordez p z) (* 0.95 d))) (setq ok nil))))
  (if ok
    (progn
      (setq a (last l) e (last r))
      (mapcar '(lambda (p q)
                 (if (<= (+ (* (- (car p) (car a)) (- (car q) (car e)))
                            (* (- (cadr p) (cadr a)) (- (cadr q) (cadr e)))) 0.0) (setq ok nil))
                 (setq a p e q))
              l r)))
  (if ok r))

(defun ai4:marco (z num / j dentro d a i q)                 ; borde grueso y num-1 lineas por dentro
  (foreach l z
    (ai4:poli (ai4:mover3 l) "AL_NIVELES" (* 0.6 k))
    (setq j 1 dentro nil)
    (while (< j num)
      (if (and (> (ai4:areasig l) 0.0) (setq d (ai4:meter l (* 1.5 k j) z)))
        (progn (setq dentro d) (ai4:poli (ai4:mover3 d) "AL_NIVELES" 0.0)))
      (setq j (1+ j)))
    (if dentro                                             ; diagonales en las esquinas
      (progn
        (setq i 0 a (last l))
        (foreach p l
          (setq q (ai4:sig i l))
          (if (< (cos (- (angle p q) (angle a p))) 0.94)
            (entmake (list '(0 . "LINE") '(8 . "AL_NIVELES")
                           (append '(10) p '(0.0)) (append '(11) (nth i dentro) '(0.0)))))
          (setq i (1+ i) a p))))))

(defun ai4:mover3 (l) (mapcar '(lambda (p) (list (car p) (cadr p) 0.0)) l))

;; ---------- LUGAR PARA LOS ROTULOS ----------
;; Busca el punto mas holgado dentro de terr y fuera de libres (contornos sin arcos).
;; fx, fy: proporcion del texto. basta: holgura suficiente; de los puntos que la
;; tienen se queda con el mas cercano al centro. Devuelve (holgura x y).
(defun ai4:barre (x0 y0 dx dy n / i j p s q ls a pena)
  (setq i 0)
  (while (<= i n)
    (setq j 0)
    (while (<= j n)
      (setq p (list (+ x0 (* i dx)) (+ y0 (* j dy))))
      (if (and (ai4:dentro p terr)
               (not (ai4:alguno '(lambda (h) (ai4:dentro p h)) libres)))
        (progn
          (setq s 1e99 ls bordes q (list (/ (car p) fx) (/ (cadr p) fy))
                pena (* 0.02 (distance p centro)))
          (while (and ls (> (- s pena) nota))
            (setq a (last (car ls)))
            (foreach b (car ls) (setq s (min s (ai4:dseg q a b)) a b))
            (setq ls (cdr ls)))
          (if (> (- (min s basta) pena) (+ nota 1e-6))
            (setq mejor (cons s p) nota (- (min s basta) pena)))))
      (setq j (1+ j)))
    (setq i (1+ i))))

(defun ai4:polo (terr libres fx fy basta / mejor nota centro bordes x0 y0 dx dy)
  (setq bordes (mapcar '(lambda (l) (mapcar '(lambda (p) (list (/ (car p) fx) (/ (cadr p) fy))) l))
                       (cons terr libres))
        x0 (ai4:minx terr) y0 (ai4:miny terr)
        dx (/ (- (ai4:maxx terr) x0) 28.0)
        dy (/ (- (ai4:maxy terr) y0) 28.0)
        centro (list (+ x0 (* 14.0 dx)) (+ y0 (* 14.0 dy)))
        nota -1e99
        mejor (cons 0.0 (ai4:entre (car terr) (caddr terr) 0.5)))
  (ai4:barre x0 y0 dx dy 28)
  (ai4:barre (- (cadr mejor) dx) (- (caddr mejor) dy) (/ dx 5.0) (/ dy 5.0) 10)
  mejor)

(defun ai4:orto (z / r)                                     ; todos los lados son horizontales o verticales?
  (setq r T)
  (foreach c z
    (mapcar '(lambda (a b)
               (if (> (min (abs (- (car a) (car b))) (abs (- (cadr a) (cadr b)))) 1e-4) (setq r nil)))
            c (append (cdr c) (list (car c)))))
  r)

;; Devuelve (x y altura giro) para un texto de "letras" x "lineas"; aire = espacio extra
(defun ai4:lugar (terr libres letras lineas altmax aire / mh f a b ha hb basta g)
  (setq g  (if (ai4:orto (cons terr libres)) 1.1 1.42)      ; margen: menos si todo es recto
        mh (+ 0.8 (* 0.83 (1- lineas)))
        f  (max 1.0 (/ (+ (* 0.42 letras altmax) aire) (+ (* mh altmax) aire)))
        basta (* g (+ aire (* mh altmax)))
        a  (ai4:polo terr libres f 1.0 basta)
        ha (/ (car a) (* g mh)))
  (cond
    ((and (> aire 0.0) (< (car a) basta))                  ; no hay tanto espacio: menos aire
      (ai4:lugar terr libres letras lineas altmax (if (> aire (* 4.0 k)) (* 0.8 aire) 0.0)))
    (T
      (if (< ha altmax)                                    ; no cabe acostado: probar parado
        (setq b (ai4:polo terr libres 1.0 f basta) hb (/ (car b) (* g mh))))
      (if (and b (< ha (* 1.7 k)) (> (min hb altmax) (* 1.3 ha))) ; parado solo si acostado queda muy chico
        (list (cadr b) (caddr b) (max (* 1.2 k) (min altmax hb)) (/ pi 2.0))
        (list (cadr a) (caddr a) (max (* 1.2 k) (min altmax ha)) 0.0)))))

;; ---------- PEDIR CONTORNOS ----------
(defun ai4:limpia (l / r)                                   ; quita esquinas repetidas
  (foreach p l
    (if (and r (equal (ai4:xy p) (ai4:xy (car r)) 0.001)) (setq r (cdr r)))
    (setq r (cons p r)))
  (if (and (cdr r) (equal (ai4:xy (car r)) (ai4:xy (last r)) 0.001)) (setq r (cdr r)))
  (reverse r))

(defun ai4:polilinea (/ s e d tipo l g inv cerrada v)       ; contorno de una polilinea dibujada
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
            (if (not (or cerrada (equal (ai4:xy (car l)) (ai4:xy (last l)) 0.001)))
              (princ "\n  Aviso: estaba abierta; se cierra con un lado recto."))
            (setq l (reverse l))
            (if inv                                        ; polilinea dibujada en espejo
              (setq l (mapcar '(lambda (q) (list (- (car q)) (cadr q) (- (caddr q)))) l))))))
      (if (/= 52 (getvar "ERRNO")) (princ "\n  No tocaste nada."))))
  l)

(defun ai4:pinta (/ a)                                      ; muestra lo ya marcado, en la planta del nivel actual
  (redraw)
  (if terrec
    (foreach c (append (list terrec) librec
                       (mapcar 'ai4:recta (apply 'append (mapcar 'car pisos))))
      (setq c (mapcar '(lambda (q) (trans (list (+ (car q) desx) (+ (cadr q) desy) 0.0) 0 1)) c)
            a (last c))
      (foreach b c (grdraw a b 3) (setq a b)))))

(defun ai4:dibuja (l)                                       ; lineas guia mientras se marca
  (while (cdr l) (grdraw (car l) (cadr l) 1) (setq l (cdr l))))

(defun ai4:esquinas (p / l a b q seguir)                    ; esquinas tocadas una por una
  (setq l (list p) seguir T)
  (while seguir
    (initget "Deshacer")
    (setq q (getpoint (car l)
              "\n  Siguiente esquina (u opuesta) [Deshacer] <Enter = terminar>: "))
    (cond
      ((null q) (setq seguir nil))
      ((= q "Deshacer")
        (if (cdr l) (setq l (cdr l)) (princ "\n  Ya solo queda la primera esquina."))
        (ai4:pinta)
        (ai4:dibuja l))
      (T (grdraw (car l) q 1) (setq l (cons q l)))))
  (setq l (reverse l))
  (if (= 2 (length l))
    (setq a (car l) b (cadr l)
          l (list a (list (car b) (cadr a) 0.0) b (list (car a) (cadr b) 0.0))))
  (mapcar '(lambda (q) (setq q (trans q 1 0)) (list (car q) (cadr q) 0.0)) l))

(defun ai4:contorno (msg extra / p l listo)                 ; extra = otras opciones; se devuelven tal cual
  (while (not listo)
    (ai4:pinta)
    (initget (strcat "Seleccionar" extra))
    (setq p (getpoint msg) l nil)
    (cond
      ((null p) (setq listo T))
      ((member p '("Igual" "Borrar")) (setq l p listo T))
      (T
        (setq l (if (= p "Seleccionar") (ai4:polilinea) (ai4:esquinas p)))
        (if l
          (progn
            (setq l (ai4:limpia l))
            (cond
              ((or (< (length l) 2) (< (abs (ai4:areasig l)) 0.001))
                (setq l nil)
                (princ "\n  Faltan esquinas o el area es cero. Repite."))
              ((ai4:cruzado (ai4:recta l))
                (setq l nil)
                (princ "\n  Los lados se cruzan. Toca las esquinas en orden, dando la vuelta. Repite."))
              (T (setq listo T)
                 (princ (strcat "\n  Area marcada: " (rtos (abs (ai4:areasig l)) 2 2) " m2, "
                                (itoa (length l)) " lados.")))))))))
  l)

;; Si algo quedo a menos de *ai4-tol* de una linea ya marcada, lo alinea con ella
(defun ai4:ajusta (l refs / i b recto r xs ys d q movio)
  (setq i 0 recto T)
  (foreach a l
    (setq b (ai4:sig i l) i (1+ i))
    (if (or (ai4:curvo a) (> (min (abs (- (car a) (car b))) (abs (- (cadr a) (cadr b)))) 1e-4))
      (setq recto nil)))
  (setq xs (apply 'append (mapcar '(lambda (c) (mapcar 'car c)) refs))
        ys (apply 'append (mapcar '(lambda (c) (mapcar 'cadr c)) refs)))
  (setq r (mapcar
            '(lambda (a)
               (if recto
                 (list (ai4:cerca (car a) xs) (ai4:cerca (cadr a) ys) 0.0)
                 (progn
                   (setq d *ai4-tol* q a)
                   (foreach c refs
                     (foreach p c
                       (if (< (distance (ai4:xy a) (ai4:xy p)) d)
                         (setq d (distance (ai4:xy a) (ai4:xy p)) q p))))
                   (list (car q) (cadr q) (caddr a)))))
            l))
  (mapcar '(lambda (a c) (if (> (distance (ai4:xy a) (ai4:xy c)) 0.001) (setq movio T))) l r)
  (if movio (princ (strcat "\n  Se alineo con una linea ya marcada (diferencia menor de "
                           (rtos (* 100.0 *ai4-tol*) 2 0) " cm).")))
  r)

(defun ai4:cerca (v l / d r)                                ; valor de l mas cercano a v, si esta en tolerancia
  (setq d *ai4-tol* r v)
  (foreach x l (if (< (abs (- x v)) d) (setq d (abs (- x v)) r x)))
  r)

;; ---------- MARCAR ----------
;; Areas libres del primer nivel: llena libres, librec y nombres
(defun ai4:pidelibres (/ listo n l q nom)
  (while (not listo)
    (setq n (1+ (length libres))
          l (ai4:contorno
              (strcat "\nNIVEL 1 - AREA LIBRE " (itoa n) ": primera esquina o [Seleccionar polilinea"
                      (if libres "/Borrar la ultima" "") "] <Enter = no hay mas>: ")
              (if libres " Borrar" "")))
    (cond
      ((null l)
        (setq areas (mapcar '(lambda (a) (ai4:red (abs (ai4:areasig a)))) libres)
              alib  (apply '+ (cons 0.0 areas))
              acon  (- aterr alib))
        (if (< acon 0.01)
          (princ "\n  Las areas libres ocupan todo el terreno. Usa Borrar para quitar la ultima.")
          (setq listo T)))
      ((= l "Borrar")
        (setq libres  (reverse (cdr (reverse libres)))
              librec  (reverse (cdr (reverse librec)))
              nombres (reverse (cdr (reverse nombres))))
        (princ "\n  Se borro la ultima area libre."))
      ((ai4:sesale (setq l (ai4:ajusta l (cons terr libres)) q (ai4:recta l)) terrec)
        (princ "\n  Esa area se sale del terreno. No se tomo en cuenta: marcala otra vez."))
      ((ai4:alguno '(lambda (o) (ai4:encima q o)) librec)
        (princ "\n  Esa area esta encima de otra area libre. No se tomo en cuenta: marcala otra vez."))
      (T
        (setq nom (getstring T (strcat "\n  Nombre <AREA VERDE " (itoa n) ">: ")))
        (if (= nom "") (setq nom (strcat "AREA VERDE " (itoa n))))
        (setq libres  (append libres (list l))
              librec  (append librec (list q))
              nombres (append nombres (list (strcase nom)))))))
  (princ (strcat "\n  NIVEL 1: " (rtos acon 2 2) " m2 construidos.")))

;; Lo construido en el nivel num (2 en adelante): una o varias partes, o igual al de abajo.
;; Devuelve (contornos zonas m2), siempre en la posicion del nivel 1.
(defun ai4:pidenivel (num / partes marcas l q z listo r)
  (while (not listo)
    (setq l (ai4:contorno
              (if partes
                (strcat "\nNIVEL " (itoa num)
                        " - otra parte construida o [Seleccionar polilinea/Borrar la ultima] <Enter = ya esta completo>: ")
                (strcat "\nNIVEL " (itoa num)
                        " - LO CONSTRUIDO: primera esquina o [Seleccionar polilinea] <Enter = igual al nivel "
                        (itoa (1- num)) ">: "))
              (if partes " Borrar" "")))
    (cond
      ((and (null l) partes)
        (setq r (list partes marcas
                      (apply '+ (mapcar '(lambda (a) (ai4:red (abs (ai4:areasig a)))) partes)))
              listo T))
      ((null l)
        (setq listo T)
        (if (> num 2)
          (setq r (last pisos))
          (progn                                           ; igual al primero: terreno menos areas libres
            (setq z (list (ai4:giro terrec)))
            (foreach o librec (setq z (ai4:resta z (list (ai4:giro o)))))
            (setq r (list nil (list z) acon)))))
      ((= l "Borrar")
        (setq partes (reverse (cdr (reverse partes))) marcas (reverse (cdr (reverse marcas))))
        (princ "\n  Se borro la ultima parte de este nivel."))
      (T
        (setq l (ai4:mover l (- desx) (- desy))
              l (ai4:ajusta l (append (list terr) libres partes (apply 'append (mapcar 'car pisos))))
              q (ai4:recta l))
        (cond
          ((ai4:alguno '(lambda (o) (ai4:encima q (car o))) marcas)
            (princ "\n  Esa parte esta encima de otra del mismo nivel. No se tomo en cuenta."))
          ((and (ai4:sesale q terrec)
                (progn (initget "Si No")
                       (/= "Si" (getkword "\n  Esa parte se sale del terreno. Es un voladizo y la quieres asi? [Si/No] <No>: "))))
            (princ "\n  No se tomo en cuenta: marcala otra vez."))
          (T
            (if (ai4:alguno '(lambda (o) (ai4:encima q o)) librec)
              (princ "\n  Aviso: pasa encima de un area libre del nivel 1. El area libre NO se descuenta."))
            (setq partes (append partes (list l))
                  marcas (append marcas (list (list (ai4:giro q))))))))))
  (princ (strcat "\n  NIVEL " (itoa num) ": " (rtos (caddr r) 2 2) " m2 construidos."))
  r)

;; ---------- CREAR OBJETOS ----------
(defun ai4:capa (nom col rgb)
  (if (not (tblsearch "LAYER" nom))
    (entmake
      (append
        (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord") (cons 2 nom) '(70 . 0) (cons 62 col))
        (if rgb (list (cons 420 rgb)))
        '((6 . "Continuous"))))))

(defun ai4:estilos (/ c d viejo b)
  (if (not (tblsearch "STYLE" "AL_ARIAL"))
    (entmake
      '((0 . "STYLE") (100 . "AcDbSymbolTableRecord") (100 . "AcDbTextStyleTableRecord")
        (2 . "AL_ARIAL") (70 . 0) (40 . 0.0) (41 . 1.0) (50 . 0.0) (71 . 0)
        (42 . 2.5) (3 . "arial.ttf") (4 . ""))))
  ;; un estilo de cota por escala y por altura de texto
  (setq destilo (strcat "AI4_" (itoa esc) "_" (itoa (fix (+ 0.5 (* 100.0 *ai4-texto*))))))
  (if (not (tblsearch "DIMSTYLE" destilo))
    (progn
      (if mac
        (progn
          (setq viejo (getvar "DIMBLK"))                   ; asi AutoCAD carga la flecha de punto
          (setvar "DIMBLK" "_DOT")
          (setvar "DIMBLK" (if (= viejo "") "." viejo))
          (if (setq b (tblobjname "BLOCK" "_DOT")) (setq b (cdr (assoc 330 (entget b)))))))
      (setq d (append (if b (list (cons 342 b))) (list
            '(40 . 1.0)                                    ; escala general
            (cons 41 (* 1.5 k))                            ; tamano del punto
            (cons 42 (* 1.5 k))                            ; separacion de la linea
            (cons 44 (* 1.5 k))                            ; extension de la linea
            (cons 140 (* *ai4-texto* k))                    ; altura del texto
            (cons 147 (* 0.8 k))                           ; espacio alrededor del texto
            '(144 . 1.0) '(73 . 0) '(74 . 0) '(77 . 1) '(78 . 0)
            '(172 . 1) '(271 . 2) '(277 . 2) '(278 . 46)   ; 2 decimales con punto
            (cons 340 (tblobjname "STYLE" "AL_ARIAL"))))
            c (list '(0 . "DIMSTYLE") '(100 . "AcDbSymbolTableRecord")
                    '(100 . "AcDbDimStyleTableRecord") (cons 2 destilo) '(70 . 0)))
      (if (null (entmake (append c '((69 . 1)) d)))        ; 69 = fondo detras del numero
        (entmake (append c d))))))

(defun ai4:poli (l capa ancho)                              ; respeta los lados curvos
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 capa)
            '(100 . "AcDbPolyline") (cons 90 (length l)) '(70 . 1) (cons 43 ancho))
      (apply 'append
        (mapcar '(lambda (p) (list (list 10 (car p) (cadr p)) (cons 42 (caddr p)))) l)))))

(defun ai4:rect (x1 y1 x2 y2 capa)
  (ai4:poli (list (list x1 y1 0.0) (list x2 y1 0.0) (list x2 y2 0.0) (list x1 y2 0.0)) capa 0.0))

(defun ai4:lazo (ent / a)                                   ; borde para un rayado
  (setq a (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element a 0 (vlax-ename->vla-object ent))
  (vlax-make-variant a))

(defun ai4:rayado (ent patron escala angulo capa / h)       ; angulo en radianes
  (setq h (vla-AddHatch ms 1 patron :vlax-true))
  (vla-AppendOuterLoop h (ai4:lazo ent))
  (vla-put-Layer h capa)
  (if (/= patron "SOLID")
    (progn (vla-put-PatternScale h escala)
           (vla-put-PatternAngle h angulo)))
  (vla-Evaluate h))

;; Relleno solido de un area libre
(defun ai4:relleno (l capa / r)
  (if mac
    (progn
      (setq r (ai4:recta l))
      (if (null
            (entmake
              (append
                (list '(0 . "HATCH") '(100 . "AcDbEntity") (cons 8 capa) '(100 . "AcDbHatch")
                      '(10 0.0 0.0 0.0) '(210 0.0 0.0 1.0) '(2 . "SOLID") '(70 . 1) '(71 . 0)
                      '(91 . 1) '(92 . 3) '(72 . 0) '(73 . 1) (cons 93 (length r)))
                (mapcar '(lambda (p) (list 10 (car p) (cadr p))) r)
                '((97 . 0) (75 . 0) (76 . 1) (98 . 1) (10 0.0 0.0 0.0)))))
        (ai4:franjas r capa)))
    (ai4:rayado (ai4:poli l capa 0.0) "SOLID" 1.0 0.0 capa)))

;; Reserva por si AutoCAD no acepta el HATCH: rellena con piezas SOLID, franja por franja
(defun ai4:franjas (l capa / ys ya yb us a)
  (setq ys (ai4:ordena (mapcar 'cadr l)))
  (while (cdr ys)
    (setq ya (car ys) yb (cadr ys) us nil)
    (if (> (- yb ya) 1e-6)
      (progn
        (setq a (last l))
        (foreach b l                                       ; lados que cruzan toda la franja
          (if (and (<= (min (cadr a) (cadr b)) (+ ya 1e-7)) (>= (max (cadr a) (cadr b)) (- yb 1e-7)))
            (setq us (cons (list (ai4:enx a b (/ (+ ya yb) 2.0)) (ai4:enx a b ya) (ai4:enx a b yb)) us)))
          (setq a b))
        (setq us (mapcar '(lambda (m) (assoc m us)) (ai4:ordena (mapcar 'car us))))
        (while (cdr us)
          (entmake
            (list '(0 . "SOLID") (cons 8 capa)
                  (list 10 (cadr (car us)) ya 0.0) (list 11 (cadr (cadr us)) ya 0.0)
                  (list 12 (caddr (car us)) yb 0.0) (list 13 (caddr (cadr us)) yb 0.0)))
          (setq us (cddr us)))))
    (setq ys (cdr ys))))

(defun ai4:enx (a b y)                                      ; x del lado a-b a la altura y
  (+ (car a) (/ (* (- (car b) (car a)) (- y (cadr a))) (- (cadr b) (cadr a)))))

;; Raya a 45 grados el primer contorno menos los demas, de cualquier forma.
;; f = 1.0 rayado normal (lo construido); f = -1.0 invertido (areas libres en la copia).
;; Son lineas dentro de un bloque, para que se seleccionen como un solo objeto.
(defun ai4:rayas (contornos capa f / paso r giro v vmax us a nom)
  (setq paso (* 3.175 k) r (sqrt 0.5)
        giro (mapcar '(lambda (c) (mapcar '(lambda (p) (list (* r (+ (* f (car p)) (cadr p)))
                                                            (* r (- (cadr p) (* f (car p)))))) c))
                     contornos)
        v    (+ (ai4:miny (car giro)) (* 0.5 paso))
        vmax (ai4:maxy (car giro)))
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
    (setq us (ai4:ordena us))
    (while (cdr us)
      (if (> (- (cadr us) (car us)) *ai4-tol*)
        (entmake
          (list '(0 . "LINE") (cons 8 capa)
                (list 10 (* f r (- (car us) v)) (* r (+ (car us) v)) 0.0)
                (list 11 (* f r (- (cadr us) v)) (* r (+ (cadr us) v)) 0.0))))
      (setq us (cddr us)))
    (setq v (+ v paso)))
  (if (setq nom (entmake '((0 . "ENDBLK") (8 . "0"))))
    (entmake (list '(0 . "INSERT") (cons 8 capa) (cons 2 nom) '(10 0.0 0.0 0.0)))))

(defun ai4:rotulo (p alto giro capa txt / m)                ; texto con fondo
  (if mac
    (progn
      (setq m (list '(0 . "MTEXT") '(100 . "AcDbEntity") (cons 8 capa) '(100 . "AcDbMText")
                    (list 10 (car p) (cadr p) 0.0) (cons 40 alto) '(41 . 0.0) '(71 . 5) '(72 . 5)
                    (cons 1 txt) '(7 . "AL_ARIAL") (cons 50 giro)))
      (if (null (entmake (append m '((90 . 3) (63 . 256) (45 . 1.25) (441 . 0))))) ; 90 = fondo
        (entmake m)))
    (progn
      (setq m (vla-AddMText ms (vlax-3d-point (list (car p) (cadr p) 0.0)) 0.0 txt))
      (vla-put-Layer m capa)
      (vla-put-StyleName m "AL_ARIAL")
      (vla-put-Height m alto)
      (vla-put-AttachmentPoint m 5)                        ; centrado
      (vla-put-InsertionPoint m (vlax-3d-point (list (car p) (cadr p) 0.0)))
      (vla-put-Rotation m giro)
      (vl-catch-all-apply 'vla-put-BackgroundFill (list m :vlax-true)))))

;; ---------- COTAS ----------
(defun ai4:cota (p1 p2 pt / d q)                            ; pt = punto de la linea de cota
  (if (> (distance p1 p2) *ai4-tol*)
    (if mac
      (progn
        (setq q (mapcar '(lambda (b m a) (+ b (- m (/ (+ a b) 2.0)))) p2 pt p1)) ; frente a p2
        (if (null
              (entmake
                (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "AL_COTAS")
                      '(100 . "AcDbDimension") (list 10 (car q) (cadr q) 0.0)
                      '(70 . 33) '(1 . "") '(71 . 5) (cons 3 destilo)
                      '(100 . "AcDbAlignedDimension")
                      (list 13 (car p1) (cadr p1) 0.0) (list 14 (car p2) (cadr p2) 0.0))))
          (setq fallas (1+ fallas))))
      (progn
        (setq d (vla-AddDimAligned ms
                  (vlax-3d-point (list (car p1) (cadr p1) 0.0))
                  (vlax-3d-point (list (car p2) (cadr p2) 0.0))
                  (vlax-3d-point (list (car pt) (cadr pt) 0.0))))
        (vla-put-Layer d "AL_COTAS")
        (vla-put-StyleName d destilo)
        (vl-catch-all-apply 'vla-put-Arrowhead1Type (list d 3))   ; 3 = punto
        (vl-catch-all-apply 'vla-put-Arrowhead2Type (list d 3))))))

;; Cota paralela al lado a-b, hacia afuera del contorno (signo = giro del contorno)
(defun ai4:lado (a b signo dist / ang g)
  (setq ang (+ (angle (ai4:xy a) (ai4:xy b)) (if (> signo 0) (- (/ pi 2.0)) (/ pi 2.0))))
  (if (ai4:curvo a)
    (progn                                                 ; curva: se escribe el largo del arco
      (setq g (angle (ai4:xy a) (ai4:xy b)))
      (if (and (> g (+ (/ pi 2.0) 0.01)) (<= g (+ (* 1.5 pi) 0.01))) (setq g (- g pi)))
      (ai4:rotulo (polar (ai4:enarco a b 0.5) ang dist) (* *ai4-texto* k) g "AL_COTAS"
                 (strcat "ARCO " (rtos (ai4:largo a b) 2 2))))
    (ai4:cota (ai4:xy a) (ai4:xy b) (polar (ai4:entre a b 0.5) ang dist))))

(defun ai4:enborde (a b terrec)                             ; el lado a-b va sobre el lindero?
  (not (ai4:alguno
         '(lambda (f)
            (> (ai4:dborde (if (ai4:curvo a) (ai4:enarco a b f) (ai4:entre a b f)) terrec) *ai4-tol*))
         '(0.0 0.25 0.5 0.75 1.0))))

;; Guarda la franja que ocupa una cota interior, para no poner ahi los rotulos
(defun ai4:estorba (a b mm / g)
  (setq g (- (angle (ai4:xy a) (ai4:xy b)) (/ pi 2.0)))
  (setq estorbos
    (cons (mapcar '(lambda (p d) (setq p (polar (ai4:xy p) g (* d k))) (list (- (car p) ox) (- (cadr p) oy)))
                  (list a b b a) (list (- mm 1.8) (- mm 1.8) (+ mm 1.8) (+ mm 1.8)))
          estorbos)))

;; ---------- COTAS DEL PLANO ----------
;; Donde se parte el lindero a-b y que tramos largos quedan partidos.
;; Devuelve (cortes filas); cada fila es una lista de tramos (desde hasta) que no se enciman.
(defun ai4:tramos (a b conts / ds c d1 d2 e i spans filas puesto f2)
  (setq c (distance (ai4:xy a) (ai4:xy b)))
  (foreach l conts
    (setq i 0)
    (foreach p l
      (setq e (ai4:sig i l) i (1+ i))
      (if (< (ai4:dseg p a b) *ai4-tol*)
        (progn
          (setq d1 (distance (ai4:xy p) (ai4:xy a)))
          (if (and (> d1 (* 2.0 *ai4-tol*)) (< d1 (- c (* 2.0 *ai4-tol*)))) (setq ds (cons d1 ds)))
          (if (and (< (ai4:dseg e a b) *ai4-tol*) (not (ai4:curvo p)))
            (setq d2 (distance (ai4:xy e) (ai4:xy a))
                  spans (cons (list (min d1 d2) (max d1 d2)) spans)))))))
  (setq ds (ai4:ordena ds))
  (foreach s (mapcar '(lambda (x) (assoc x (mapcar '(lambda (s) (cons (- (cadr s) (car s)) s)) spans)))
                     (ai4:ordena (mapcar '(lambda (s) (- (cadr s) (car s))) spans)))
    (setq s (cdr s))                                       ; de menor a mayor
    (if (and (< (- (cadr s) (car s)) (- c (* 2.0 *ai4-tol*)))
             (ai4:alguno '(lambda (x) (and (> x (+ (car s) (* 2.0 *ai4-tol*)))
                                           (< x (- (cadr s) (* 2.0 *ai4-tol*))))) ds)
             (not (ai4:alguno '(lambda (f) (ai4:alguno '(lambda (o) (equal o s 0.02)) f)) filas)))
      (progn
        (setq puesto nil f2 nil)
        (foreach f filas
          (if (and (not puesto)
                   (not (ai4:alguno '(lambda (o) (and (< (car s) (- (cadr o) 0.02)) (> (cadr s) (+ (car o) 0.02)))) f)))
            (setq f (cons s f) puesto T))
          (setq f2 (append f2 (list f))))
        (setq filas (if puesto f2 (append f2 (list (list s))))))))
  (list ds filas))

(defun ai4:margenes (terr conts / s i b mm g r)             ; mm que ocupan las cotas: (izq abajo der arriba)
  (setq s (ai4:areasig terr) i 0 r '(8.0 8.0 8.0 8.0))
  (foreach a terr
    (setq b (ai4:sig i terr) i (1+ i)
          g (if (ai4:curvo a) nil (ai4:tramos a b conts))
          mm (+ 12.5 (if (car g) (* 7.0 (1+ (length (cadr g)))) 0.0))
          g (+ (angle (ai4:xy a) (ai4:xy b)) (if (> s 0) (- (/ pi 2.0)) (/ pi 2.0)))
          r (mapcar 'max r (list (- (* mm (cos g))) (- (* mm (sin g))) (* mm (cos g)) (* mm (sin g))))))
  r)

(defun ai4:repetida (a b / u)                               ; un tramo del lindero ya da esa medida?
  (ai4:alguno
    '(lambda (h)
       (ai4:alguno
         '(lambda (g)
            (setq u (mapcar '- (car g) (ai4:xy a)))
            (and (equal u (mapcar '- (cadr g) (ai4:xy b)) 0.02)
                 (< (abs (+ (* (car u) (- (car b) (car a))) (* (cadr u) (- (cadr b) (cadr a)))))
                    (* 0.02 (distance (ai4:xy a) (ai4:xy b))))))
         (list h (reverse h))))
    puestas))

(defun ai4:tramo (a b d1 d2 c mm / p q)                     ; cota de una parte del lindero a-b
  (setq p (ai4:entre a b (/ d1 c)) q (ai4:entre a b (/ d2 c))
        puestas (cons (list p q) puestas))
  (ai4:lado (append p '(0.0)) q s (* mm k)))

(defun ai4:acotar (terr libres / i j s b c g ant puestas hechas sl afuera op terrec mm)
  ;; Linderos: tramos parciales, tramos largos de los niveles, y la medida total
  (setq i 0 s (ai4:areasig terr) terrec (ai4:recta terr))
  (foreach a terr
    (setq b (ai4:sig i terr) i (1+ i) c (distance (ai4:xy a) (ai4:xy b)))
    (if (ai4:curvo a)
      (ai4:lado a b s (* 6.0 k))
      (progn
        (setq g (ai4:tramos a b libres) mm 8.0)
        (if (car g)
          (progn
            (setq ant 0.0)
            (foreach v (append (car g) (list c))
              (if (> (- v ant) *ai4-tol*)
                (progn (ai4:tramo a b ant v c mm) (setq ant v))))
            (foreach f (cadr g)
              (setq mm (+ mm 7.0))
              (foreach x f (ai4:tramo a b (car x) (cadr x) c mm)))
            (setq mm (+ mm 7.0))))
        (ai4:tramo a b 0.0 c c mm))))
  ;; Lados interiores, sin repetir los compartidos ni los que ya se leen en el lindero
  (foreach l libres
    (setq sl (ai4:areasig l) i 0 op nil)
    (foreach a l                                           ; lados que ya tienen cota
      (setq b (ai4:sig i l))
      (if (or (ai4:enborde a b terrec) (and (not (ai4:curvo a)) (ai4:repetida a b)))
        (setq op (cons i op)))
      (setq i (1+ i)))
    (setq i 0)
    (foreach a l
      (setq b (ai4:sig i l) afuera (ai4:enborde a b terrec))
      (cond
        ((and afuera (ai4:curvo a))                         ; parte de un lindero curvo
          (if (not (ai4:alguno '(lambda (q) (equal (ai4:largo a b) q 0.02))
                            (mapcar '(lambda (p q) (if (ai4:curvo p) (ai4:largo p q) -1.0))
                                    terr (append (cdr terr) (list (car terr))))))
            (ai4:lado a b sl (* -5.0 k))))
        ((member i op))
        ((ai4:alguno '(lambda (h)
                     (or (and (equal (ai4:xy a) (car h) 0.02) (equal (ai4:xy b) (cadr h) 0.02))
                         (and (equal (ai4:xy b) (car h) 0.02) (equal (ai4:xy a) (cadr h) 0.02))))
                  hechas)
          (setq op (cons i op)))
        ((and (ai4:rectp l) (member (rem (+ i 2) 4) op)))   ; el lado opuesto ya tiene cota
        (T                                                 ; hacia afuera, salvo que ahi haya
           (setq c (polar (if (ai4:curvo a) (ai4:enarco a b 0.5) (ai4:entre a b 0.5)) ; otra area mas chica
                          (+ (angle (ai4:xy a) (ai4:xy b)) (if (> sl 0) (- (/ pi 2.0)) (/ pi 2.0)))
                          k))
           (setq mm (if (ai4:alguno '(lambda (o) (and (< (abs (ai4:areasig o)) (abs sl))
                                                      (ai4:dentro c (ai4:recta o))))
                                    libres)
                      -5.0 5.0))
           (ai4:lado a b sl (* mm k))
           (if (not (ai4:curvo a)) (ai4:estorba a b (if (> sl 0) mm (- mm))))
           (setq hechas (cons (list (ai4:xy a) (ai4:xy b)) hechas) op (cons i op))))
      (setq i (1+ i)))))

;; Prueba la hoja vertical (plantas al lado o una sobre otra) y la horizontal, y se queda
;; con la que permite dibujar mas grande: (escala ancho alto columnas)
(defun ai4:acomoda (/ tmp r cw ch)
  (foreach f (list (list *ai4-ancho* *ai4-alto* 2) (list *ai4-ancho* *ai4-alto* 1) (list *ai4-alto* *ai4-ancho* 2))
    (setq cw  (/ (car f) (caddr f))
          ch  (/ (- (cadr f) tablah 4.0) (- 3 (caddr f)))
          tmp '(50 75 100 125 150 200 250 300 400 500 750 1000 1500 2000 2500 5000 10000))
    (while (and (cdr tmp)
                (or (> (+ (/ (* w 1000.0) (car tmp)) (car mar) (caddr mar)) cw)
                    (> (+ (/ (* h 1000.0) (car tmp)) (cadr mar) (cadddr mar) 14.0) ch))) ; 14 = titulo
      (setq tmp (cdr tmp)))
    (if (or (null r) (< (max 100 (car tmp)) (max 100 (car r)))) (setq r (cons (car tmp) f))))
  r)

;; ---------- LA HOJA ----------
;; Lugar para un rotulo sin tapar las cotas interiores; si asi queda muy chico, las ignora
(defun ai4:libre (l huecos letras lineas altmax aire / r s)
  (setq r (ai4:lugar l (append huecos estorbos) letras lineas altmax aire))
  (if (and estorbos (< (caddr r) (* 0.7 altmax)))
    (progn (setq s (ai4:lugar l huecos letras lineas altmax aire))
           (if (> (caddr s) (* 1.3 (caddr r))) (setq r s))))
  r)

;; Lugar para el rotulo de un nivel en lo que se ve de el: (x y altura giro) o nil
(defun ai4:lugarzona (zonas letras lineas altmax num / r d g fuera huecos)
  (foreach z zonas
    (setq fuera nil huecos nil)
    (foreach l z
      (setq g (ai4:areasig l) d (if (> g 0) (ai4:meter l (* 1.5 k (1- num)) z)))
      (if d (setq l d))
      (if (> g 0) (setq fuera (cons l fuera)) (setq huecos (cons l huecos))))
    (foreach l fuera
      (setq d (ai4:libre l huecos letras lineas altmax (* 3.0 k)))
      (if (or (null r) (> (caddr d) (caddr r))) (setq r d))))
  r)

;; copia = nil: verde, nombres y m2.  copia = T: AL en rayado rojo y 1N, 2N, 3N
;; cx = centro, cy = centro del espacio (mm de papel)
(defun ai4:planta (copia cx cy / ox oy abajo arriba estorbos i p pend txt lugar nn mov)
  (setq ox (- (+ sx (* k (+ cx (/ (- (car mar) (caddr mar)) 2.0)))) (/ (+ x1 x2) 2.0))
        oy (- (+ sy (* k (+ cy (/ (- (+ (cadr mar) 14.0) (cadddr mar)) 2.0)))) (/ (+ y1 y2) 2.0))
        mov '(lambda (l) (ai4:mover l ox oy))
        arriba (apply 'append (mapcar '(lambda (piso) (apply 'append (cadr piso))) pisos)))
  ;; Lo construido, areas libres y lindero
  (ai4:rayas (mapcar mov (cons terrec librec)) "AL_CONSTRUIDO" 1.0)
  (foreach a (mapcar mov libres)
    (if copia
      (ai4:rayas (list (ai4:recta a)) "AL_LIBRE_ROJO" -1.0)
      (ai4:relleno a "AL_LIBRE"))
    (ai4:poli a "AL_TEXTOS" (* 0.2 k)))
  (ai4:poli (ai4:mover terr ox oy) "AL_LINDERO" (* 0.3 k))
  ;; Un marco mas por cada nivel
  (setq i 2)
  (foreach vis vistas
    (foreach z vis (ai4:marco (mapcar mov z) i))
    (setq i (1+ i)))
  (ai4:acotar (ai4:mover terr ox oy)
              (mapcar mov (append libres (apply 'append (mapcar 'car pisos)))))
  ;; Rotulos de las areas libres
  (setq i 0)
  (foreach a librec
    (setq txt (if copia "AL" (strcat (nth i nombres) "\\P" (rtos (nth i areas) 2 2) " m2"))
          p (if copia
              (ai4:libre a arriba 2 1 (* 5.0 k) 0.0)
              (ai4:libre a arriba (max 9 (strlen (nth i nombres))) 2 (* *ai4-texto* k) 0.0))
          i (1+ i))
    (ai4:rotulo (list (+ ox (car p)) (+ oy (cadr p))) (caddr p) (cadddr p) "AL_TEXTOS" txt))
  ;; Rotulo de cada nivel. Si un nivel queda tapado por el de arriba, se escriben juntos
  (setq i 1)
  (while (<= i niv)
    (setq pend (append pend (list i))
          nn   (length pend)
          txt  ""
          p    0)
    (foreach j pend
      (setq txt (strcat txt (if (= txt "") "" (if copia "-" "\\P"))
                  (cond (copia (strcat (itoa j) "N"))
                        ((= nn 1) (strcat "AREA CONSTRUIDA\\PNIVEL " (itoa j) "\\P" (rtos (nth (1- j) nivs) 2 2) " m2"))
                        (T (strcat "NIVEL " (itoa j) ": " (rtos (nth (1- j) nivs) 2 2) " m2"))))))
    (setq nn (cond (copia (list (- (* 3 nn) 1) 1 10.0)) ((= nn 1) (list 15 3 *ai4-texto*)) (T (list 18 nn *ai4-texto*)))
          lugar (if (= i 1)
                  (ai4:libre terrec (append librec arriba) (car nn) (cadr nn) (* (caddr nn) k) (* 9.0 k))
                  (ai4:lugarzona (nth (- i 2) vistas) (car nn) (cadr nn) (* (caddr nn) k) i)))
    (cond
      ((and (< i niv) (or (null lugar) (< (caddr lugar) (* 1.25 k)))))
      (lugar
        (ai4:rotulo (list (+ ox (car lugar)) (+ oy (cadr lugar))) (caddr lugar) (cadddr lugar) "AL_TEXTOS" txt)
        (setq pend nil)))
    (setq i (1+ i)))
  ;; Titulo
  (setq abajo (- (/ (- (+ oy y1) sy) k) (cadr mar)))
  (ai4:ct cx (- abajo 4.0) 4.0 1 (if copia *ai4-titulo2* *ai4-titulo1*) nil)
  (ai4:ct cx (- abajo 10.0) 2.5 1 (strcat "ESC: 1 : " (itoa esc)) nil))

;; ---------- CUADRO RESUMEN DE AREAS ----------
;; Medidas en mm de papel desde la esquina de la hoja. col = nil (color de la capa) o (indice rgb)
(defun ai4:color (col)
  (if col (list (cons 62 (car col)) (cons 420 (cadr col)))))

(defun ai4:ct (x y alto just txt col)                       ; texto
  (entmake
    (append (list '(0 . "TEXT") '(8 . "AL_TEXTOS")) (ai4:color col)
      (list '(7 . "AL_ARIAL")
            (list 10 (+ sx (* k x)) (+ sy (* k y)) 0.0) (list 11 (+ sx (* k x)) (+ sy (* k y)) 0.0)
            (cons 40 (* k alto)) (cons 1 txt) (cons 72 just) '(73 . 2)))))

(defun ai4:cl (xa ya xb yb col)                             ; linea
  (entmake
    (append (list '(0 . "LINE") '(8 . "AL_MARCO")) (ai4:color col)
      (list (list 10 (+ sx (* k xa)) (+ sy (* k ya)) 0.0)
            (list 11 (+ sx (* k xb)) (+ sy (* k yb)) 0.0)))))

(defun ai4:cf (xa ya xb yb col)                             ; fondo de color
  (entmake
    (append (list '(0 . "SOLID") '(8 . "AL_MARCO")) (ai4:color col)
      (mapcar '(lambda (c p) (list c (+ sx (* k (car p))) (+ sy (* k (cadr p))) 0.0))
              '(10 11 12 13)
              (list (list xa ya) (list xb ya) (list xa yb) (list xb yb))))))

(defun ai4:cr (xa ya xb yb)                                 ; recuadro
  (ai4:rect (+ sx (* k xa)) (+ sy (* k ya)) (+ sx (* k xb)) (+ sy (* k yb)) "AL_MARCO"))

(defun ai4:ch (xa ya xb yb paso inv col / c p q)            ; rayado a 45; inv = hacia el otro lado
  (setq c (+ (- ya xb) (* 0.5 paso)))
  (while (< c (- yb xa))
    (setq p (max xa (- ya c)) q (min xb (- yb c)))
    (if (> (- q p) 0.05)
      (if inv
        (ai4:cl (- (+ xa xb) p) (+ p c) (- (+ xa xb) q) (+ q c) col)
        (ai4:cl p (+ p c) q (+ q c) col)))
    (setq c (+ c paso))))

(defun ai4:cabe (txt alto ancho)                            ; achica la letra si no cabe
  (min alto (/ ancho (* 0.92 (max 1 (strlen txt))))))

(defun ai4:ordinal (i)
  (if (<= i 10)
    (strcat "AREA "
            (nth (1- i) '("PRIMER" "SEGUNDO" "TERCER" "CUARTO" "QUINTO"
                          "SEXTO" "SEPTIMO" "OCTAVO" "NOVENO" "DECIMO"))
            " NIVEL")
    (strcat "AREA NIVEL " (itoa i))))

(defun ai4:cuadro (terr / xa xb xm y yt alto i j m gris rojo verde claro oscuro negro blanco txt)
  (setq xa (- (/ han 2.0) 85.0) xb (+ xa 170.0) xm (+ xa 94.0)
        gris   '(8 9211020)                                ; lineas finas
        oscuro '(250 3227210)                              ; franja del titulo
        claro  '(254 14738922)                             ; franja de la sumatoria
        verde  '(3 11265203)                               ; verde de area libre
        rojo   '(1 12582912)
        negro  '(250 2105376)
        blanco '(7 16711422)
        yt (- tablah 6.0) y (- yt 9.0))
  ;; Titulo
  (ai4:cf xa y xb yt oscuro)
  (ai4:ct (/ (+ xa xb) 2.0) (+ y 4.5) 4.0 1 "RESUMEN DE AREAS" blanco)
  ;; Terreno
  (ai4:cl xa y xb y nil)
  (setq txt (if (ai4:rectp terr)
              (strcat "AREA DEL TERRENO  (" (rtos (- (ai4:maxx terr) (ai4:minx terr)) 2 2) " x "
                      (rtos (- (ai4:maxy terr) (ai4:miny terr)) 2 2) ")")
              (strcat "AREA DEL TERRENO  (PERIMETRO " (rtos (ai4:perim terr) 2 2) " m)")))
  (ai4:cr (+ xa 3.5) (- y 6.9) (+ xa 13.0) (- y 2.1))
  (ai4:ct (+ xa 16.5) (- y 4.5) 2.6 0 txt nil)
  (ai4:ct (- xb 3.5) (- y 4.5) 3.6 2 (strcat (rtos aterr 2 2) " m2") nil)
  (setq y (- y 9.0))
  (ai4:cl xa y xb y nil)
  ;; Encabezados
  (ai4:ct (/ (+ xa xm) 2.0) (- y 3.0) 2.2 1 "AREA CONSTRUIDA" nil)
  (ai4:ct (/ (+ xm xb) 2.0) (- y 3.0) 2.2 1 "AREA LIBRE" nil)
  (ai4:cl xm y xm 6.0 nil)
  (setq y (- y 6.0))
  (ai4:cl xa y xb y nil)
  ;; Niveles: un marco mas por cada nivel (hasta 3)
  (setq alto (/ (- y 16.0) (length nivs)) i 0)
  (foreach a nivs
    (setq m (- y (* alto (+ i 0.5))) j 0)
    (if (> i 0) (ai4:cl xa (+ m (/ alto 2.0)) xm (+ m (/ alto 2.0)) gris))
    (while (<= j (min i 2))
      (ai4:cr (+ xa 3.5 (* 0.7 j)) (- m (- 2.4 (* 0.7 j))) (- (+ xa 13.0) (* 0.7 j)) (+ m (- 2.4 (* 0.7 j))))
      (setq j (1+ j)))
    (setq j (* 0.7 (1- j)))
    (ai4:ch (+ xa 3.5 j) (- m (- 2.4 j)) (- (+ xa 13.0) j) (+ m (- 2.4 j)) 1.6 nil gris)
    (setq i (1+ i))
    (ai4:ct (+ xa 16.5) m 2.4 0 (ai4:ordinal i) nil)
    (ai4:ct (- xm 3.5) m 2.4 2 (strcat (rtos a 2 2) " m2") nil))
  ;; Areas libres: mitad verde (hoja 1) y mitad rayado rojo (copia AL)
  (setq alto (/ (- y 16.0) (max 1 (length areas))) i 0)
  (foreach a areas
    (setq m (- y (* alto (+ i 0.5))) txt (nth i nombres))
    (if (> i 0) (ai4:cl xm (+ m (/ alto 2.0)) xb (+ m (/ alto 2.0)) gris))
    (ai4:cf (+ xm 3.5) (- m 2.4) (+ xm 8.25) (+ m 2.4) verde)
    (ai4:ch (+ xm 8.25) (- m 2.4) (+ xm 13.0) (+ m 2.4) 1.4 T rojo)
    (ai4:cr (+ xm 3.5) (- m 2.4) (+ xm 13.0) (+ m 2.4))
    (ai4:ct (+ xm 16.5) m (ai4:cabe txt 2.4 34.0) 0 txt nil)
    (ai4:ct (- xb 3.5) m 2.4 2 (strcat (rtos a 2 2) " m2") nil)
    (setq i (1+ i)))
  (if (null areas) (ai4:ct (/ (+ xm xb) 2.0) (- y (/ alto 2.0)) 2.4 1 "SIN AREA LIBRE" nil))
  ;; Totales
  (ai4:cf xa 6.0 xm 16.0 claro)
  (ai4:cf xm 6.0 xb 16.0 verde)
  (foreach f (list (list xa xm "SUMATORIA DE TODOS LOS NIVELES" (apply '+ nivs))
                   (list xm xb "TOTAL DE AREA LIBRE" alib))
    (setq txt (strcat (rtos (cadddr f) 2 2) " m2"))
    (ai4:ct (- (cadr f) 3.5) 11.0 3.4 2 txt negro)
    (ai4:ct (+ (car f) 3.5) 11.0                           ; el titulo usa lo que deja libre el numero
            (ai4:cabe (caddr f) 2.4 (- (cadr f) (car f) 10.0 (* 3.4 0.72 (strlen txt))))
            0 (caddr f) negro))
  (ai4:cl xa 16.0 xb 16.0 nil)
  (ai4:poli (mapcar '(lambda (p) (list (+ sx (* k (car p))) (+ sy (* k (cadr p))) 0.0))
                   (list (list xa 6.0) (list xb 6.0) (list xb yt) (list xa yt)))
           "AL_MARCO" (* 0.4 k)))

;; ---------- PDF ----------
(defun ai4:pt2 (p / a)
  (setq p (trans (list (car p) (cadr p) 0.0) 0 2)
        a (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill a (list (car p) (cadr p)))
  (vlax-make-variant a))

(defun ai4:pdf (p1 p2 ruta / lay papel w h)
  (setq lay (vla-get-Layout ms))
  (vla-put-ConfigName lay "DWG To PDF.pc3")
  (vla-RefreshPlotDeviceInfo lay)
  (foreach n (vlax-safearray->list (vlax-variant-value (vla-GetCanonicalMediaNames lay)))
    (if (and (null papel)
             (wcmatch (strcase (vla-GetLocaleMediaName lay n))
                      (strcat "*" (strcase *ai4-papel*) "*")))
      (setq papel n)))
  (if (null papel)
    (progn
      (princ (strcat "\nNo encontre el papel " *ai4-papel*
                     " en DWG To PDF.pc3. El plano si quedo dibujado: sacalo con PLOT."))
      nil)
    (progn
      (vla-put-CanonicalMediaName lay papel)
      (vla-put-PaperUnits lay 1)                           ; milimetros
      (vla-GetPaperSize lay 'w 'h)
      (vla-put-PlotRotation lay (if (eq (> w h) (> han hal)) 0 1)) ; vertical u horizontal
      (vla-SetWindowToPlot lay (ai4:pt2 p1) (ai4:pt2 p2))
      (vla-put-PlotType lay 4)                             ; ventana
      (vla-put-UseStandardScale lay :vlax-false)
      (vla-SetCustomScale lay 1.0 k)                       ; 1 mm = k metros
      (vla-put-CenterPlot lay :vlax-true)
      (vl-catch-all-apply 'vla-put-StyleSheet (list lay *ai4-estilo*))
      (vla-put-PlotWithPlotStyles lay :vlax-true)
      (setvar "BACKGROUNDPLOT" 0)
      (= :vlax-true (vla-PlotToFile (vla-get-Plot doc) ruta)))))

;; ---------- PDF EN MAC ----------
;; Pagina guardada en Model: (impresora ancho alto) en mm
(defun ai4:pagina (/ d m)
  (if (and (setq d (dictsearch (namedobjdict) "ACAD_LAYOUT"))
           (setq m (dictsearch (cdr (assoc -1 d)) "Model")))
    (list (cdr (assoc 2 m)) (cdr (assoc 44 m)) (cdr (assoc 45 m)))))

(defun ai4:sirve (g)                                        ; esa pagina es PDF y cabe la hoja?
  (and g (car g) (cadr g) (caddr g)
       (wcmatch (strcase (car g)) "*PDF*")
       (>= (min (cadr g) (caddr g)) *ai4-ancho*)
       (>= (max (cadr g) (caddr g)) *ai4-alto*)))

(defun ai4:pdfmac (p1 p2 ruta / propia ult)
  (setq propia (ai4:sirve (ai4:pagina)))
  (if (findfile ruta) (vl-file-delete ruta))
  (command "_.-PLOT" "_Y" "Model"
           (if propia "" *ai4-pdf*)
           (if propia "" *ai4-papelmac*)
           "_M" (if (> han hal) "_L" "_P") "_N"            ; milimetros, orientacion, no de cabeza
           "_W" (trans p1 0 1) (trans p2 0 1)
           (strcat "1=" (rtos k 2 8))                      ; 1 mm = k metros
           "_C" "_Y" *ai4-estilo* "_Y" "_A")
  ;; Algunas versiones preguntan antes si se guarda en archivo
  (setq ult (getvar "LASTPROMPT"))
  (if (and (> (getvar "CMDACTIVE") 0) ult (wcmatch ult "*/No]*")) (command "_Y"))
  (if (> (getvar "CMDACTIVE") 0) (command ruta "_N" "_Y"))
  (while (> (getvar "CMDACTIVE") 0) (command))             ; si algo no coincidio, cancela
  (if (findfile ruta) (if propia "Model" "A3")))

(defun ai4:ayudapdf ()
  (princ (strcat "\nEl plano SI quedo dibujado, pero AutoCAD no creo el PDF solo. Sacalo asi:"
                 "\n  1. Escribe PLOT y elige DWG To PDF o el boton Save as PDF."
                 "\n  2. Papel OFICIO vertical; en What to Print elige Window y toca dos esquinas del marco."
                 "\n  3. Escala: 1 mm = " (rtos k 2 3) " unidades. Centrado. Estilo monochrome.ctb.")))

(defun ai4:guardar (ruta / r p1 p2)                         ; devuelve T si se creo el PDF
  (setq p1 (list sx sy 0.0)
        p2 (list (+ sx (* k han)) (+ sy (* k hal)) 0.0))
  (cond
    (mac
      (setq r (ai4:pdfmac p1 p2 ruta))
      (if (= r "A3")
        (princ "\n  Salio en papel A3 a escala correcta. Para OFICIO configura la pagina de Model (PAGESETUP).")))
    ((vl-catch-all-error-p (setq r (vl-catch-all-apply 'ai4:pdf (list p1 p2 ruta))))
      (princ (strcat "\nFallo el PDF: " (vl-catch-all-error-message r)))
      (setq r nil)))
  (if r (princ (strcat "\nPDF guardado: " ruta)) (ai4:ayudapdf)))

;; ---------- COMANDO ----------
(defun c:AREASNIVELES (/ *error* mac abierto fallas doc ms viejos terr terrec libres librec nombres
                          areas alib acon aterr desx desy ref niv pisos nivs vistas esc k destilo
                          x1 y1 x2 y2 w h mar tablah han hal cols sx sy ruta tmp n i q)

  (defun *error* (msg)
    (foreach v viejos (setvar (car v) (cdr v)))
    (redraw)
    (if doc (vla-EndUndoMark doc))
    (if abierto (progn (command-s "_.UNDO" "_End") (setq abierto nil)))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*ANULA*,*SALIR*")))
      (princ (strcat "\nError: " msg)))
    (if (and msg *ai4-ultimo*)
      (princ "\nLos niveles que ya terminaste siguen guardados: repite AREASNIVELES y elige Continuar."))
    (princ))

  (setq mac (not (wcmatch (strcase (getvar "PLATFORM")) "*WINDOWS*"))
        fallas 0 desx 0.0 desy 0.0
        viejos (mapcar '(lambda (v) (cons v (getvar v)))
                       '("OSMODE" "CMDECHO" "BACKGROUNDPLOT" "CECOLOR" "CELTYPE" "CELWEIGHT"
                         "DIMZIN" "FILEDIA")))
  (setvar "CECOLOR" "BYLAYER")                             ; cada objeto toma el color de su capa
  (setvar "CELTYPE" "BYLAYER")
  (setvar "CELWEIGHT" -1)
  (setvar "DIMZIN" 0)                                      ; escribe 12.50 y no 12.5
  (setvar "OSMODE" 33)                                     ; ENDpoint + INTersection

  (cond
    ((= 0 (getvar "TILEMODE"))
      (princ "\nPasate a la pestana Model y vuelve a escribir AREASNIVELES."))

    ;; 1. Terreno, una sola vez para todos los niveles
    ((progn
       (if *ai4-ultimo*
         (progn
           (initget "Continuar Nuevo")
           (if (= "Continuar"
                  (getkword (strcat "\nYa hay un terreno marcado con " (itoa (1+ (length (nth 3 *ai4-ultimo*))))
                                    " nivel(es). [Continuar/Nuevo] <Nuevo>: ")))
             (setq terr (car *ai4-ultimo*) libres (cadr *ai4-ultimo*)
                   nombres (caddr *ai4-ultimo*) pisos (nth 3 *ai4-ultimo*)
                   librec (mapcar 'ai4:recta libres) q T))))
       (princ "\nToca las esquinas en orden, en la CARA EXTERNA del muro, no en el eje.")
       (if (null terr)
         (setq terr (ai4:contorno "\nTERRENO - primera esquina o [Seleccionar polilinea]: " "")))
       (null terr))
      (princ "\nNo se marco el terreno."))

    (T
      (setq terrec (ai4:recta terr)
            aterr  (ai4:red (abs (ai4:areasig terr))))
      ;; 2. Nivel 1: solo se marcan las areas libres
      (if q
        (setq areas (mapcar '(lambda (a) (ai4:red (abs (ai4:areasig a)))) libres)
              alib  (apply '+ (cons 0.0 areas))
              acon  (- aterr alib))
        (ai4:pidelibres))
      (setq *ai4-ultimo* (list terr libres nombres pisos))
      (ai4:pinta)

      ;; 3. Niveles de arriba: solo se marca lo construido
      (setq n (1+ (length pisos)))
      (initget 6)
      (setq niv (getint (strcat "\nCuantos niveles son en total <" (itoa n) ">: ")))
      (if (null niv) (setq niv n))
      (while (> (1+ (length pisos)) niv) (setq pisos (reverse (cdr (reverse pisos)))))
      (if (< (1+ (length pisos)) niv)
        (setq ref (getpoint (strcat "\nSi cada planta esta en otro lugar, toca en la del NIVEL 1 una esquina"
                                    " que se repita en todas <Enter = estan en el mismo lugar>: "))))
      (if ref (setq ref (trans ref 1 0)))
      (while (< (1+ (length pisos)) niv)
        (setq i (+ 2 (length pisos)))
        (if ref
          (progn
            (initget 1)
            (setq q (trans (getpoint (strcat "\nNIVEL " (itoa i) " - toca ESA MISMA esquina en la planta de este nivel: ")) 1 0)
                  desx (- (car q) (car ref)) desy (- (cadr q) (cadr ref)))))
        (setq pisos (append pisos (list (ai4:pidenivel i)))
              *ai4-ultimo* (list terr libres nombres pisos)))
      (redraw)
      (setq nivs   (cons acon (mapcar 'caddr pisos))
            vistas (ai4:visibles)
            tablah (+ 46.0 (* 7.0 (max 2 niv (length libres)))))

      ;; 4. Escala: la mas grande que cabe
      (setq tmp (append terrec (apply 'append (mapcar '(lambda (p) (apply 'append (apply 'append (cadr p)))) pisos)))
            x1 (ai4:minx tmp) y1 (ai4:miny tmp) x2 (ai4:maxx tmp) y2 (ai4:maxy tmp)
            w  (- x2 x1) h (- y2 y1)
            mar (ai4:margenes terr (append libres (apply 'append (mapcar 'car pisos))))
            tmp (ai4:acomoda)
            han (cadr tmp) hal (caddr tmp) cols (cadddr tmp)
            n (max 100 (car tmp)))
      (initget 6)
      (if (null (setq esc (getint (strcat "\nEscala 1: <" (itoa n) ">: "))))
        (setq esc n))
      (if (< esc (car tmp))
        (progn (princ (strcat "\nA 1:" (itoa esc) " no cabe en la hoja. Uso 1:" (itoa n) "."))
               (setq esc n)))
      (setq k (/ esc 1000.0))                              ; metros por cada mm de papel

      ;; 5. Lugar de la hoja nueva
      (setvar "OSMODE" 0)
      (setq q (getpoint "\nToca un lugar vacio para el plano nuevo <Enter = a la derecha de todo>: "))
      (if q
        (setq q (trans q 1 0) sx (car q) sy (cadr q))
        (setq sx (+ (car (getvar "EXTMAX")) (* 20.0 k)) sy y1))

      (setvar "CMDECHO" 0)
      (if mac                                              ; todo el dibujo se deshace con un solo U
        (progn (command "_.UNDO" "_Begin") (setq abierto T))
        (progn (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
                     ms  (vla-get-ModelSpace doc))
               (vla-StartUndoMark doc)))
      (ai4:capa "AL_LINDERO"    7 nil)                      ; blanco: se imprime negro
      (ai4:capa "AL_NIVELES"    7 nil)
      (ai4:capa "AL_CONSTRUIDO" 8 11053224)                 ; gris
      (ai4:capa "AL_LIBRE"      3 12116912)                 ; verde claro
      (ai4:capa "AL_LIBRE_ROJO" 1 16711680)                 ; rojo, tambien al imprimir
      (ai4:capa "AL_COTAS"      7 nil)
      (ai4:capa "AL_TEXTOS"     7 nil)
      (ai4:capa "AL_MARCO"      7 nil)
      (ai4:estilos)

      ;; 6. Dibujar: marco, las dos plantas y el cuadro
      (princ "\nDibujando...")
      (ai4:rect sx sy (+ sx (* k han)) (+ sy (* k hal)) "AL_MARCO")
      (if (= cols 2)
        (progn
          (setq tmp (/ (+ hal tablah) 2.0))
          (ai4:planta nil (* han 0.25) tmp)
          (ai4:planta T   (* han 0.75) tmp))
        (progn
          (setq tmp (/ (- hal tablah) 4.0))
          (ai4:planta nil (/ han 2.0) (+ tablah (* 3.0 tmp)))
          (ai4:planta T   (/ han 2.0) (+ tablah tmp))))
      (ai4:cuadro terr)

      (if mac (progn (command "_.UNDO" "_End") (setq abierto nil)))
      (setq tmp (list (+ sx (* k han)) (+ sy (* k hal)) 0.0))
      (if mac
        (command "_.ZOOM" "_W" (trans (list sx sy 0.0) 0 1) (trans tmp 0 1))
        (vla-ZoomWindow (vlax-get-acad-object) (vlax-3d-point (list sx sy 0.0)) (vlax-3d-point tmp)))
      (if (> fallas 0)
        (princ (strcat "\nAviso: AutoCAD no acepto " (itoa fallas) " cotas.")))

      (princ (strcat "\nTerreno " (rtos aterr 2 2) " = construida nivel 1 " (rtos acon 2 2)
                     " + libre " (rtos alib 2 2) " m2"
                     "\nSumatoria de todos los niveles: " (rtos (apply '+ nivs) 2 2) " m2"))

      ;; 7. El PDF
      (if (setq ruta (getfiled "Guardar el PDF"
                       (strcat (getvar "DWGPREFIX") (ai4:sinext (getvar "DWGNAME")) "_AREAS")
                       "pdf" 1))
        (progn
          (setvar "FILEDIA" 0)
          (setvar "BACKGROUNDPLOT" 0)
          (ai4:guardar (strcat (ai4:sinext ruta) ".pdf")))
        (princ "\nPlano dibujado, sin PDF."))))
  (*error* nil))

(princ "\nListo. Escribe AREASNIVELES para usarlo.")
(princ)
