;;; ============================================================
;;; PLANOCALLES3.LSP  -  Aceras y calles alrededor de un terreno
;;; Comando: PLANOCALLES3
;;;
;;; 1. Selecciona el terreno (polilinea) o marca sus esquinas.
;;; 2. Haz clic en cada lado que da a una calle y escribe sus anchos.
;;; 3. Enter para dibujar.
;;;
;;; Medidas Diferentes: pregunta acera y calle en cada lado que marcas.
;;; Medidas Iguales: usa los mismos anchos en todos los lados.
;;; Acota cada ancho y dibuja en color 7 (negro en fondo claro).
;;;
;;; Funciona con terrenos cuadrados o irregulares. Unidades: metros.
;;; ============================================================

;;; ---------- Valores iniciales (puedes cambiarlos aqui) ----------
(if (null *p3-acera*) (setq *p3-acera* 0.70))   ; ancho de acera
(if (null *p3-calle*) (setq *p3-calle* 1.00))   ; ancho de calle
(if (null *p3-radio*) (setq *p3-radio* 0.50))   ; radio de esquinas
(if (null *p3-ext*)   (setq *p3-ext*   2.00))   ; cuanto sigue la calle
(if (null *p3-alt*)   (setq *p3-alt*   0.35))   ; altura de texto
(if (null *p3-nom*)   (setq *p3-nom*   "CALLE")); texto de la calle
(if (null *p3-cruce*) (setq *p3-cruce* "T"))    ; T, Cruz o Esquina
(if (null *p3-prin*)  (setq *p3-prin*  "Horizontal")) ; calle que pasa de largo
(if (null *p3-cotas*) (setq *p3-cotas* "Si"))   ; apartar cotas
(if (null *p3-anchos*) (setq *p3-anchos* "Si")) ; acotar aceras y calles
(if (null *p3-modo*) (setq *p3-modo* "Diferentes")) ; Diferentes o Iguales
(setq *p3-color* 7)                             ; 7 = negro en fondo claro

;;; ---------- Vectores 2D ----------
(defun p3:2d (p) (list (float (car p)) (float (cadr p))))
(defun p3:mas (p v k)
  (list (+ (car p) (* k (car v))) (+ (cadr p) (* k (cadr v)))))
(defun p3:res (p q) (list (- (car p) (car q)) (- (cadr p) (cadr q))))
(defun p3:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun p3:cruz (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun p3:neg (v) (list (- (car v)) (- (cadr v))))
(defun p3:uni (p q / d)
  (setq d (distance p q))
  (list (/ (- (car q) (car p)) d) (/ (- (cadr q) (cadr p)) d)))
(defun p3:corte (p u q v)
  (inters p (p3:mas p u 1.0) q (p3:mas q v 1.0) nil))

;;; ---------- Terreno ----------
;; Quita puntos repetidos y alineados; deja sentido antihorario
(defun p3:limpiar (vs / r p n i a b c area otra)
  (setq r nil)
  (foreach p vs
    (if (or (null r) (> (distance p (car r)) 1e-6)) (setq r (cons p r))))
  (setq r (reverse r))
  (if (and (> (length r) 1) (< (distance (car r) (last r)) 1e-6)) (setq r (cdr r)))
  (setq otra T)
  (while (and otra (> (length r) 2))
    (setq otra nil n (length r) i 0)
    (while (and (< i n) (not otra))
      (setq a (nth (rem (+ i n -1) n) r) b (nth i r) c (nth (rem (1+ i) n) r))
      (if (< (abs (p3:cruz (p3:uni a b) (p3:uni b c))) 1e-4)
        (setq otra T r (p3:quitar i r)))
      (setq i (1+ i))))
  (setq area 0.0 n (length r) i 0)
  (while (< i n)
    (setq area (+ area (p3:cruz (nth i r) (nth (rem (1+ i) n) r))) i (1+ i)))
  (if (< area 0.0) (reverse r) r))

(defun p3:quitar (k lst / i r x)
  (setq i 0)
  (foreach x lst (if (/= i k) (setq r (cons x r))) (setq i (1+ i)))
  (reverse r))

(defun p3:vertices (e / ed tipo r x v arco)
  (setq ed (entget e) tipo (cdr (assoc 0 ed)))
  (if (= tipo "LWPOLYLINE")
    (foreach x ed
      (cond ((= (car x) 10)
             (setq r (cons (p3:2d (trans (list (cadr x) (caddr x)
                                               (cond ((cdr (assoc 38 ed))) (0.0)))
                                         e 0)) r)))
            ((and (= (car x) 42) (/= (cdr x) 0.0)) (setq arco T))))
    (progn
      (setq v (entnext e))
      (while (and v (= (cdr (assoc 0 (entget v))) "VERTEX"))
        (setq r (cons (p3:2d (trans (cdr (assoc 10 (entget v))) e 0)) r)
              v (entnext v)))))
  (if arco (princ "\nAviso: el terreno tiene arcos; se toman como lados rectos."))
  (reverse r))

(defun p3:pedir-puntos (/ p r u)
  (setq p (getpoint "\nPrimera esquina del terreno: "))
  (while p
    (setq r (cons p r))
    (if (cdr r) (grdraw (cadr r) p 2))
    (setq p (getpoint p "\nSiguiente esquina <Enter para cerrar>: ")))
  (setq u nil)
  (foreach p r (setq u (cons (p3:2d (trans p 1 0)) u)))
  u)

(defun p3:pedir-terreno (/ ss vs listo)
  (while (not listo)
    (princ "\nSelecciona la polilinea del terreno (haz clic en su borde) <Enter para marcar esquinas>: ")
    (setvar "ERRNO" 0)
    (setq ss (ssget "_+.:E:S" '((0 . "LWPOLYLINE,POLYLINE"))))
    (cond (ss (setq vs (p3:vertices (ssname ss 0)) listo T))
          ((= (getvar "ERRNO") 52) (setq vs (p3:pedir-puntos) listo T))
          (T (princ "\nAhi no hay una polilinea. Intenta de nuevo."))))
  vs)

;;; ---------- Lados ----------
(defun p3:pi (vs i) (nth (rem (+ i (* 2 (length vs))) (length vs)) vs))
(defun p3:dir (vs i) (p3:uni (p3:pi vs i) (p3:pi vs (1+ i))))
(defun p3:largo (vs i) (distance (p3:pi vs i) (p3:pi vs (1+ i))))

;; Un ochavo es un lado corto que corta la esquina entre dos lados
(defun p3:ochavo (vs j / d a b)
  (setq d (p3:dir vs j) a (p3:dir vs (1- j)) b (p3:dir vs (1+ j)))
  (and (> (length vs) 4)
       (< (p3:largo vs j) (* 0.40 (min (p3:largo vs (1- j)) (p3:largo vs (1+ j)))))
       (> (p3:cruz a d) 0.34) (> (p3:cruz d b) 0.34)
       (> (p3:dot a d) 0.17) (> (p3:dot d b) 0.17)))

(defun p3:dist-lado (p a b / u k)
  (setq u (p3:uni a b) k (p3:dot (p3:res p a) u))
  (setq k (max 0.0 (min k (distance a b))))
  (distance p (p3:mas a u k)))

(defun p3:lado-cercano (vs p / i n d dm im)
  (setq i 0 n (length vs))
  (while (< i n)
    (setq d (p3:dist-lado p (p3:pi vs i) (p3:pi vs (1+ i))))
    (if (or (null dm) (< d dm)) (setq dm d im i))
    (setq i (1+ i)))
  im)

;;; ---------- Datos de cada calle marcada: (lado acera calle nombre orden)
;;; ---------- Datos de calculo: (lado P Q u n acera calle nombre orden largo)
(defun p3:datos (vs s / u)
  (setq u (p3:dir vs (car s)))
  (list (car s) (p3:pi vs (car s)) (p3:pi vs (1+ (car s))) u
        (list (cadr u) (- (car u)))
        (nth 1 s) (nth 2 s) (nth 3 s) (nth 4 s) (p3:largo vs (car s))))
(defun p3:o1 (s) (p3:mas (nth 1 s) (nth 4 s) (nth 5 s)))
(defun p3:o2 (s) (p3:mas (nth 1 s) (nth 4 s) (+ (nth 5 s) (nth 6 s))))

(defun p3:vecino (i paso / j k)
  (setq j (rem (+ i paso nl) nl) k (rem (+ i paso paso nl nl) nl))
  (cond ((assoc j ds))
        ((and (/= k i) (p3:ochavo vs j)) (assoc k ds))))

;; T si la calle s pasa de largo frente a la calle w
(defun p3:principal (s w / a b)
  (cond ((= *p3-prin* "Horizontal")
         (setq a (abs (car (nth 3 s))) b (abs (car (nth 3 w)))))
        ((= *p3-prin* "Vertical")
         (setq a (abs (cadr (nth 3 s))) b (abs (cadr (nth 3 w)))))
        (T (setq a 0.0 b 0.0)))
  (if (equal a b 1e-3) (< (nth 8 s) (nth 8 w)) (> a b)))

;;; ---------- Calculo del trazo ----------
(defun p3:seg (p q b)
  (if (> (distance p q) 1e-6) (setq segs (cons (list p q b) segs))))
(defun p3:pon (i c p) (setq fin (cons (cons (+ (* 10 i) c) p) fin)))
(defun p3:da (i c) (cdr (assoc (+ (* 10 i) c) fin)))

;; Redondea la esquina x entre los rayos a y b. Agrega el arco y
;; devuelve (tangente-en-a tangente-en-b distancia)
(defun p3:redondeo (x a b r lmax / cs th tn d p q g)
  (setq cs (max -1.0 (min 1.0 (p3:dot a b)))
        th (atan (abs (p3:cruz a b)) cs)
        tn (/ (sin (* 0.5 th)) (max 1e-9 (cos (* 0.5 th))))
        r  (min r (* lmax tn))
        d  (if (> tn 1e-9) (/ r tn) 0.0)
        p  (p3:mas x a d) q (p3:mas x b d)
        g  (* 0.25 (- pi th))
        g  (/ (sin g) (cos g)))
  (if (> (p3:cruz a b) 0.0) (setq g (- g)))
  (p3:seg p q g)
  (list p q d))

;; Linea de corte entre pa y pb; d = direccion de la calle
(defun p3:quiebre (pa pb d / k w z m o)
  (setq k (p3:uni pa pb) w (distance pa pb) o *p3-alt*
        z (min (* 0.5 w) (* 2.0 *p3-alt*)) m (p3:mas pa k (* 0.5 w)))
  (setq cortes
    (cons (list (p3:mas pa k (- o))
                (p3:mas m k (* -0.5 z))
                (p3:mas (p3:mas m k (* -0.2 z)) d (* 0.5 z))
                (p3:mas (p3:mas m k (* 0.2 z)) d (* -0.5 z))
                (p3:mas m k (* 0.5 z))
                (p3:mas pb k o))
          cortes)))

;; Extremo sin calle vecina. fw = T si es el final del lado
(defun p3:libre (s fw / i v d j q n c1 c2 g p1 p2)
  (setq i (car s) n (nth 4 s)
        v (if fw (nth 2 s) (nth 1 s))
        d (if fw (nth 3 s) (p3:neg (nth 3 s)))
        j (if fw (1+ i) (1- i))
        q (p3:dir vs j)
        g (if fw (p3:cruz (nth 3 s) q) (p3:cruz q (nth 3 s)))
        c1 (if fw 3 1) c2 (if fw 4 2))
  (if (< g -0.34)
    ;; esquina entrante: la calle termina contra el lado vecino
    (setq p1 (p3:corte (p3:o1 s) d v q) p2 (p3:corte (p3:o2 s) d v q))
    (progn
      (setq q  (p3:mas v d *p3-ext*)
            p1 (p3:mas q n (nth 5 s))
            p2 (p3:mas q n (+ (nth 5 s) (nth 6 s))))
      (setq aceras (cons (list v q) aceras))
      (p3:quiebre q p2 d)))
  (p3:pon i c1 p1)
  (p3:pon i c2 p2))

;; Prolonga la calle s despues del cruce, en direccion d.
;; pa = punto en su linea cercana, pb = punto en la lejana (o nil)
(defun p3:prolongar (s d pa pb / k o1 e1 e2)
  (setq o1 (p3:o1 s) k (p3:dot (p3:res pa o1) d))
  (if pb (setq k (max k (p3:dot (p3:res pb o1) d))))
  (setq e1 (p3:mas o1 d (+ k *p3-ext*))
        e2 (p3:mas e1 (nth 4 s) (nth 6 s)))
  (p3:seg pa e1 0.0)
  (if pb (p3:seg pb e2 0.0))
  (p3:quiebre e1 e2 d)
  e2)

;; Encuentro del final de la calle s con el inicio de la calle w
(defun p3:encuentro (s w / u v is iw lm g tipo r f f2 f3 ri re)
  (setq u (nth 3 s) v (nth 3 w) is (car s) iw (car w) r *p3-radio*
        lm (* 0.45 (min (nth 9 s) (nth 9 w)))
        g (p3:cruz u v)
        tipo (if (or (<= g 0.0) (> (p3:dot u v) 0.82)) "Esquina" *p3-cruce*)
        ri r re r)
  (if (= tipo "Esquina")
    (if (> g 0.0)
      (setq re (+ r (min (nth 6 s) (nth 6 w))))
      (setq ri (+ r (min (nth 6 s) (nth 6 w))))))
  ;; bordillo junto al terreno
  (setq f (p3:redondeo (p3:corte (p3:o1 s) u (p3:o1 w) v) (p3:neg u) v ri lm))
  (p3:pon is 3 (car f))
  (p3:pon iw 1 (cadr f))
  (cond
    ((= tipo "Esquina")
     (setq f (p3:redondeo (p3:corte (p3:o2 s) u (p3:o2 w) v) (p3:neg u) v re lm))
     (p3:pon is 4 (car f))
     (p3:pon iw 2 (cadr f)))
    ((= tipo "Cruz")
     (setq f  (p3:redondeo (p3:corte (p3:o1 s) u (p3:o2 w) v) u v r lm)
           f2 (p3:redondeo (p3:corte (p3:o2 s) u (p3:o1 w) v) (p3:neg u) (p3:neg v) r lm)
           f3 (p3:redondeo (p3:corte (p3:o2 s) u (p3:o2 w) v) u (p3:neg v) r lm))
     (p3:pon iw 2 (cadr f))
     (p3:pon is 4 (car f2))
     (p3:prolongar s u (car f) (car f3))
     (p3:prolongar w (p3:neg v) (cadr f2) (cadr f3)))
    ((p3:principal s w)
     (setq f (p3:redondeo (p3:corte (p3:o1 s) u (p3:o2 w) v) u v r lm))
     (p3:pon iw 2 (cadr f))
     (p3:pon is 4 (p3:prolongar s u (car f) nil)))
    (T
     (setq f (p3:redondeo (p3:corte (p3:o2 s) u (p3:o1 w) v) (p3:neg u) (p3:neg v) r lm))
     (p3:pon is 4 (car f))
     (p3:pon iw 2 (p3:prolongar w (p3:neg v) (cadr f) nil)))))

;; Devuelve (segmentos lineas-de-acera cortes textos)
(defun p3:calcular (vs sts / nl ds fin segs aceras cortes textos s w i a c m g h)
  (setq nl (length vs))
  (foreach s sts (setq ds (cons (p3:datos vs s) ds)))
  (foreach s ds
    (if (setq w (p3:vecino (car s) 1)) (p3:encuentro s w) (p3:libre s T))
    (if (not (p3:vecino (car s) -1)) (p3:libre s nil)))
  (foreach s ds
    (setq i (car s) a (nth 5 s) c (nth 6 s))
    (p3:seg (p3:da i 1) (p3:da i 3) 0.0)
    (p3:seg (p3:da i 2) (p3:da i 4) 0.0)
    ;; textos, siempre legibles desde abajo o desde la derecha
    (setq m (p3:mas (nth 1 s) (nth 3 s) (* 0.5 (nth 9 s)))
          g (atan (cadr (nth 3 s)) (car (nth 3 s))))
    (if (< g 0.0) (setq g (+ g pi pi)))
    (cond ((> g (* pi 1.5556)) (setq g (- g pi pi)))
          ((> g (* pi 0.5556)) (setq g (- g pi))))
    (setq h (min *p3-alt* (* 0.6 a) (/ (nth 9 s) 5.0)))
    (setq textos (cons (list "ACERA" (p3:mas m (nth 4 s) (* 0.5 a)) h g) textos))
    (setq h (min (* 1.25 *p3-alt*) (* 0.6 c) (/ (nth 9 s) (max 1 (strlen (nth 7 s))))))
    (if (/= (nth 7 s) "")
      (setq textos (cons (list (nth 7 s) (p3:mas m (nth 4 s) (+ a (* 0.5 c))) h g) textos))))
  (list segs aceras cortes textos))

;;; ---------- Vista previa ----------
(defun p3:gr (p q col)
  (grdraw (trans (list (car p) (cadr p) 0.0) 0 1)
          (trans (list (car q) (cadr q) 0.0) 0 1) col))

(defun p3:previa (vs sts / r x i)
  (redraw)
  (if sts
    (progn
      (setq r (p3:calcular vs sts))
      (foreach x (car r) (p3:gr (car x) (cadr x) 3))
      (foreach x (cadr r) (p3:gr (car x) (cadr x) 3))
      (foreach x (caddr r)
        (setq i 0)
        (while (< i (1- (length x)))
          (p3:gr (nth i x) (nth (1+ i) x) 3) (setq i (1+ i))))
      (foreach x sts (p3:gr (p3:pi vs (car x)) (p3:pi vs (1+ (car x))) 1)))))

;;; ---------- Dibujo ----------
(defun p3:capa (n col)
  (if (not (tblsearch "LAYER" n))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 n) '(70 . 0)
                   (cons 62 col) '(6 . "Continuous")))))

;; pts = lista de (punto curvatura)
(defun p3:pline (pts cerrada capa / l x)
  (setq l (list (cons 70 (if cerrada 1 0)) (cons 90 (length pts))
                '(100 . "AcDbPolyline") (cons 62 *p3-color*) (cons 8 capa)
                '(100 . "AcDbEntity") '(0 . "LWPOLYLINE")))
  (foreach x pts
    (setq l (cons (cons 42 (cadr x)) (cons (cons 10 (car x)) l))))
  (entmake (reverse l)))

(defun p3:volteado (s) (list (cadr s) (car s) (- (caddr s))))

;; Une los segmentos que se tocan para formar polilineas continuas
(defun p3:unir (segs / cad punta hay s resto vuelta r pts)
  (while segs
    (setq cad (list (car segs)) segs (cdr segs) vuelta 0)
    (while (< vuelta 2)
      (setq hay T)
      (while hay
        (setq hay nil resto nil punta (cadr (car cad)))
        (foreach s segs
          (cond (hay (setq resto (cons s resto)))
                ((equal (car s) punta 1e-6) (setq hay s))
                ((equal (cadr s) punta 1e-6) (setq hay (p3:volteado s)))
                (T (setq resto (cons s resto)))))
        (if hay (setq cad (cons hay cad) segs (reverse resto))))
      ;; al voltear, se sigue uniendo por el otro extremo
      (setq cad (mapcar 'p3:volteado (reverse cad)) vuelta (1+ vuelta)))
    (setq cad (reverse cad) pts nil)
    (foreach s cad (setq pts (cons (list (car s) (caddr s)) pts)))
    (if (and (> (length cad) 2) (equal (cadr (last cad)) (car (car cad)) 1e-6))
      (setq r (cons (list (reverse pts) T) r))
      (setq r (cons (list (reverse (cons (list (cadr (last cad)) 0.0) pts)) nil) r))))
  r)

(defun p3:texto (x / p)
  (setq p (list (car (cadr x)) (cadr (cadr x)) 0.0))
  (entmake (list '(0 . "TEXT") '(100 . "AcDbEntity") '(8 . "TEXTOS") (cons 62 *p3-color*)
                 '(100 . "AcDbText") (cons 10 p) (cons 40 (caddr x))
                 (cons 1 (car x)) (cons 50 (cadddr x))
                 (cons 7 (getvar "TEXTSTYLE")) '(72 . 1) (cons 11 p)
                 '(100 . "AcDbText") '(73 . 2))))

(defun p3:dibujar (r / x p l)
  (p3:capa "CALLES" 7)
  (p3:capa "ACERAS" 7)
  (p3:capa "TEXTOS" 7)
  (foreach x (p3:unir (car r)) (p3:pline (car x) (cadr x) "CALLES"))
  (foreach x (cadr r)
    (p3:pline (list (list (car x) 0.0) (list (cadr x) 0.0)) nil "ACERAS"))
  (foreach x (caddr r)
    (setq l nil)
    (foreach p x (setq l (cons (list p 0.0) l)))
    (p3:pline (reverse l) nil "CALLES"))
  (foreach x (cadddr r) (p3:texto x)))

;;; ---------- Cotas: las aparta para que no queden sobre la calle ----------
(defun p3:cotas (vs sts / ss i e ed s d tipo g lst dm mov n x p nuevo fl)
  (setq n 0)
  (if (setq ss (ssget "_X" (list '(0 . "DIMENSION") (cons 410 (getvar "CTAB")))))
    (foreach x sts
      (setq s (p3:datos vs x) lst nil dm nil i 0 mov (+ (nth 5 s) (nth 6 s)))
      (while (< i (sslength ss))
        (setq e (ssname ss i) ed (entget e) i (1+ i)
              fl (cdr (assoc 70 ed)) tipo (logand fl 7))
        (if (< tipo 2)
          (progn
            (setq g (if (= tipo 0)
                      (cdr (assoc 50 ed))
                      (angle (p3:2d (cdr (assoc 13 ed))) (p3:2d (cdr (assoc 14 ed)))))
                  d (p3:alt s (cdr (assoc 10 ed))))
            (if (and (< (abs (p3:cruz (list (cos g) (sin g)) (nth 3 s))) 0.02)
                     (> d 0.001)
                     (p3:en-lado s (cdr (assoc 13 ed)) d)
                     (p3:en-lado s (cdr (assoc 14 ed)) d))
              (progn (setq lst (cons e lst))
                     (if (or (null dm) (< d dm)) (setq dm d)))))))
      (if (and dm (< dm (+ mov (* 0.5 *p3-alt*))))
        (foreach e lst
          (setq ed (entget e) p (cdr (assoc 10 ed))
                nuevo (p3:correr p (nth 4 s) mov)
                ed (subst (cons 10 nuevo) (assoc 10 ed) ed))
          (if (= 128 (logand 128 (cdr (assoc 70 ed))))
            (setq ed (subst (cons 11 (p3:correr (cdr (assoc 11 ed)) (nth 4 s) mov))
                            (assoc 11 ed) ed)))
          (if (entmod ed) (progn (entupd e) (setq n (1+ n))))))))
  n)
(defun p3:correr (p v k)
  (list (+ (car p) (* k (car v))) (+ (cadr p) (* k (cadr v))) (caddr p)))
(defun p3:alt (s p) (p3:dot (p3:res (p3:2d p) (nth 1 s)) (nth 4 s)))
(defun p3:en-lado (s p d / k h tol)
  (setq k (p3:dot (p3:res (p3:2d p) (nth 1 s)) (nth 3 s))
        h (p3:alt s p) tol (* 0.02 (nth 9 s)))
  (and (> k (- tol)) (< k (+ (nth 9 s) tol)) (<= h (min d (nth 5 s)))))

;;; ---------- Cotas del ancho de aceras y calles ----------
;; Datos del texto que AutoCAD genero dentro de una cota
(defun p3:mtexto (e / b x r)
  (setq b (cdr (assoc 2 (entget e))))
  (if b (setq x (tblobjname "BLOCK" b)))
  (while (and x (not r) (setq x (entnext x)))
    (if (= (cdr (assoc 0 (entget x))) "MTEXT") (setq r (entget x))))
  r)

;; Cota existente que sirve de modelo: una que nace en una esquina del terreno
(defun p3:modelo (vs / ss i e q v r)
  (setq ss (ssget "_X" (list '(0 . "DIMENSION") (cons 410 (getvar "CTAB")))) i 0)
  (while (and ss (not r) (< i (sslength ss)))
    (setq e (ssname ss i) q (cdr (assoc 13 (entget e))) i (1+ i))
    (if q (foreach v vs (if (< (distance (p3:2d q) v) 0.02) (setq r e)))))
  r)

;; Devuelve (estilo altura flecha marca separacion), en metros
(defun p3:formato (vs / e est d x h esc k)
  (setq e (p3:modelo vs)
        est (if e (cdr (assoc 3 (entget e))) (getvar "DIMSTYLE"))
        d (tblsearch "DIMSTYLE" est)
        x (p3:val 140 d 0.18) esc (p3:val 40 d 1.0))
  (if (<= x 0.0) (setq x 0.18))
  (if (<= esc 0.0) (setq esc 1.0))
  (if e (setq h (cdr (assoc 40 (p3:mtexto e)))))
  (if (null h) (setq h (* x esc)))
  (if (or (< h 0.05) (> h 1.0)) (setq h (* 0.7 *p3-alt*)))
  (setq k (/ 1.0 x))
  (list est h (* k (p3:val 41 d 0.18)) (* k (p3:val 142 d 0.0))
        (* k (abs (p3:val 147 d 0.09)))))
(defun p3:val (c d def / x)
  (setq x (cdr (assoc c d)))
  (if x x def))

;; Crea una cota de p a q con el texto centrado en tx y girado
(defun p3:cota (p q tx giro h fmt)
  (entmake
    (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "COTAS")
          (cons 62 *p3-color*) '(100 . "AcDbDimension")
          (cons 10 (p3:3d q)) (cons 11 (p3:3d tx))
          '(70 . 161) '(1 . "") '(71 . 5) (cons 3 (car fmt)) (cons 53 giro)
          '(100 . "AcDbAlignedDimension")
          (cons 13 (p3:3d p)) (cons 14 (p3:3d q))
          (list -3
            (list "ACAD" '(1000 . "DSTYLE") '(1002 . "{")
                  '(1070 . 40)  '(1040 . 1.0)
                  '(1070 . 140) (cons 1040 h)
                  '(1070 . 41)  (cons 1040 (* h (nth 2 fmt)))
                  '(1070 . 142) (cons 1040 (* h (nth 3 fmt)))
                  '(1070 . 147) (cons 1040 (* h (nth 4 fmt)))
                  '(1070 . 73)  '(1070 . 0)    ; texto no forzado a horizontal
                  '(1070 . 74)  '(1070 . 0)
                  '(1070 . 75)  '(1070 . 1)    ; sin lineas de referencia
                  '(1070 . 76)  '(1070 . 1)
                  '(1070 . 77)  '(1070 . 0)
                  '(1070 . 172) '(1070 . 1)
                  '(1070 . 174) '(1070 . 0)
                  (cons 1070 176) (cons 1070 *p3-color*)
                  (cons 1070 177) (cons 1070 *p3-color*)
                  (cons 1070 178) (cons 1070 *p3-color*)
                  '(1070 . 279) '(1070 . 2)    ; texto libre, sin directriz
                  '(1070 . 289) '(1070 . 2)
                  '(1002 . "}"))))))
(defun p3:3d (p) (list (car p) (cadr p) 0.0))

;; Prueba el giro hasta que el texto quede paralelo a la calle
(defun p3:cota-girada (p q tx g h fmt / an giros m v a listo e hecho)
  (setq an (angle p q)
        giros (list (if (< (abs g) 0.0005) 0.0005 g) (+ g pi pi) (- g an) (+ (- g an) pi)))
  (while (and giros (not listo))
    (if e (entdel e))
    (setq e nil)
    (if (p3:cota p q tx (car giros) h fmt)
      (progn
        (setq e (entlast) hecho T m (p3:mtexto e))
        (cond ((null m) (setq listo T))
              (T (setq v (cdr (assoc 11 m))
                       a (if v (angle '(0.0 0.0) (p3:2d v)) (p3:val 50 m 0.0)))
                 (if (> (cos (- a g)) 0.999) (setq listo T))))))
    (setq giros (cdr giros)))
  hecho)

(defun p3:anchos (vs sts / fmt x s g dr dl h p0 p1 p3 tx n o c nom)
  (p3:capa "COTAS" 7)
  (setq fmt (p3:formato vs) n 0)
  (foreach x sts
    (setq s (p3:datos vs x)
          g (atan (cadr (nth 3 s)) (car (nth 3 s))))
    (if (< g 0.0) (setq g (+ g pi pi)))
    (cond ((> g (* pi 1.5556)) (setq g (- g pi pi)))
          ((> g (* pi 0.5556)) (setq g (- g pi))))
    (setq dr (list (cos g) (sin g))
          h  (min (nth 1 fmt) (* 0.45 (nth 5 s)) (* 0.45 (nth 6 s)))
          nom (max 5 (strlen (nth 7 s)))
          ;; a un cuarto del lado, sin tocar los textos ACERA y CALLE
          dl (max (* 0.25 (nth 9 s))
                  (+ (* 0.5 nom (min (* 1.25 *p3-alt*) (* 0.6 (nth 6 s)))) (* 1.5 h)))
          dl (min dl (max 0.0 (- (* 0.5 (nth 9 s)) (* 0.5 h))))
          p0 (p3:mas (p3:mas (nth 1 s) (nth 3 s) (* 0.5 (nth 9 s))) dr dl)
          p1 (p3:mas p0 (nth 4 s) (nth 5 s))
          p3 (p3:mas p1 (nth 4 s) (nth 6 s))
          o  (* 2.1 h))
    (setq tx (p3:mas (p3:mas p0 (nth 4 s) (* 0.5 (nth 5 s))) dr o))
    (if (p3:cota-girada p0 p1 tx g h fmt) (setq n (1+ n)))
    (setq tx (p3:mas (p3:mas p1 (nth 4 s) (* 0.5 (nth 6 s))) dr o))
    (if (p3:cota-girada p1 p3 tx g h fmt) (setq n (1+ n))))
  n)

;;; ---------- Preguntas ----------
(defun p3:num (msg val cero / r)
  (initget (if cero 4 6))
  (setq r (getreal (strcat "\n" msg " <" (rtos val 2 2) ">: ")))
  (if r r val))
(defun p3:op (msg ops val / r)
  (initget ops)
  (setq r (getkword (strcat "\n" msg " <" val ">: ")))
  (if r r val))

(defun p3:configurar (/ r)
  (setq *p3-acera* (p3:num "Ancho de acera" *p3-acera* nil)
        *p3-calle* (p3:num "Ancho de calle" *p3-calle* nil)
        r (getstring T (strcat "\nTexto de la calle <" *p3-nom* ">: ")))
  (if (/= r "") (setq *p3-nom* r))
  (setq *p3-radio* (p3:num "Radio de las esquinas (0 = recta)" *p3-radio* T)
        *p3-ext*   (p3:num "Cuanto se prolonga la calle fuera del terreno" *p3-ext* nil)
        *p3-alt*   (p3:num "Altura de texto" *p3-alt* nil)
        *p3-cruce* (p3:op "Encuentro de calles [T/Cruz/Esquina]" "T Cruz Esquina" *p3-cruce*))
  (if (= *p3-cruce* "T")
    (setq *p3-prin* (p3:op "Calle que pasa de largo [Horizontal/Vertical/Primera]"
                           "Horizontal Vertical Primera" *p3-prin*)))
  (setq *p3-cotas* (p3:op "Apartar las cotas que estorban [Si/No]" "Si No" *p3-cotas*)
        *p3-anchos* (p3:op "Acotar el ancho de aceras y calles [Si/No]" "Si No" *p3-anchos*))
  (princ "\nEl ancho y el texto nuevos se usan en los lados que marques desde ahora."))

;;; ---------- Lados marcados ----------
;; Resalta en amarillo el lado i para saber cual se esta midiendo
(defun p3:resaltar (vs i / a b n k)
  (setq a (p3:pi vs i) b (p3:pi vs (1+ i)) n (p3:dir vs i)
        n (list (cadr n) (- (car n))) k 0)
  (while (< k 4)
    (p3:gr (p3:mas a n (* k 0.04)) (p3:mas b n (* k 0.04)) 2)
    (setq k (1+ k))))

(defun p3:quitar-lado (i sts / x r)
  (foreach x sts (if (/= (car x) i) (setq r (cons x r))))
  (reverse r))

;; Agrega el lado i, o cambia sus medidas si ya estaba marcado
(defun p3:poner-lado (vs i sts orden / viejo a c nom)
  (setq viejo (assoc i sts) nom *p3-nom*
        a (if viejo (nth 1 viejo) *p3-acera*)
        c (if viejo (nth 2 viejo) *p3-calle*))
  (if viejo (setq orden (nth 4 viejo) nom (nth 3 viejo)))
  (if (= *p3-modo* "Diferentes")
    (progn
      (p3:resaltar vs i)
      (princ (strcat "\nLado de " (rtos (p3:largo vs i) 2 2) " m (en amarillo)"))
      (setq a (p3:num "  Ancho de ACERA en este lado" a nil)
            c (p3:num "  Ancho de CALLE en este lado" c nil))
      ;; quedan como propuesta para el siguiente lado
      (setq *p3-acera* a *p3-calle* c)))
  (cons (list i a c nom orden) (p3:quitar-lado i sts)))

;;; ---------- Comando ----------
(defun c:PLANOCALLES3 (/ *error* osm ech vs sts p i x sigue r n orden m)
  (defun *error* (msg)
    (if osm (setvar "OSMODE" osm))
    (if ech (setvar "CMDECHO" ech))
    (redraw)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*")))
      (princ (strcat "\nError en PLANOCALLES3: " msg)))
    (princ))
  (setq vs (p3:pedir-terreno))
  (if vs (setq vs (p3:limpiar vs)))
  (if (or (null vs) (< (length vs) 3))
    (princ "\nEl terreno necesita al menos 3 esquinas.")
    (progn
      (setq *p3-modo* (p3:op "Medidas de aceras y calles [Diferentes/Iguales]"
                             "Diferentes Iguales" *p3-modo*))
      (if (= *p3-modo* "Iguales")
        (setq *p3-acera* (p3:num "Ancho de acera" *p3-acera* nil)
              *p3-calle* (p3:num "Ancho de calle" *p3-calle* nil)))
      (setq osm (getvar "OSMODE") ech (getvar "CMDECHO") sigue T orden 0)
      (setvar "OSMODE" 0)
      (princ "\nMarca cada lado con calle. Otro clic en un lado marcado sirve para cambiarlo o quitarlo.")
      (while sigue
        (initget "Todos Configurar Borrar")
        (setq p (getpoint "\nClic en un lado con calle [Todos/Configurar/Borrar] <Enter = dibujar>: "))
        (cond
          ((null p) (setq sigue nil))
          ((= p "Borrar") (setq sts nil))
          ((= p "Configurar") (p3:configurar))
          ((= p "Todos")
           (setq i 0)
           (while (< i (length vs))
             (if (and (not (assoc i sts)) (not (p3:ochavo vs i)))
               (progn
                 (setq orden (1+ orden) sts (p3:poner-lado vs i sts orden))
                 (p3:previa vs sts)))
             (setq i (1+ i))))
          (T
           (setq i (p3:lado-cercano vs (p3:2d (trans p 1 0))))
           (cond
             ((null (assoc i sts))
              (setq orden (1+ orden) sts (p3:poner-lado vs i sts orden)))
             ((or (= *p3-modo* "Iguales")
                  (= (p3:op "Ese lado ya tiene calle [Cambiar/Quitar]" "Cambiar Quitar" "Cambiar")
                     "Quitar"))
              (setq sts (p3:quitar-lado i sts)))
             (T (setq sts (p3:poner-lado vs i sts orden))))))
        (p3:previa vs sts))
      (redraw)
      (setvar "OSMODE" osm)
      (if (null sts)
        (princ "\nNo se marco ningun lado; no se dibujo nada.")
        (progn
          (setq r (p3:calcular vs sts) n 0 m 0)
          (setvar "CMDECHO" 0)
          (command "_.UNDO" "_Begin")
          (p3:dibujar r)
          (if (= *p3-cotas* "Si") (setq n (p3:cotas vs sts)))
          (if (= *p3-anchos* "Si") (setq m (p3:anchos vs sts)))
          (command "_.UNDO" "_End")
          (setvar "CMDECHO" ech)
          (princ (strcat "\nListo: " (itoa (length sts)) " calle(s) dibujada(s), "
                         (itoa m) " cota(s) de ancho agregada(s), "
                         (itoa n) " cota(s) apartada(s)."))))))
  (princ))

(princ "\nPLANOCALLES3 cargado. Escribe PLANOCALLES3 para empezar.")
(princ)
