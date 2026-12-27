;;; ============================================================
;;; PLANOCALLES.LSP  -  Aceras y calles alrededor de un terreno
;;; Comando: PLANOCALLES
;;;
;;; 1. Selecciona el terreno (polilinea) o marca sus esquinas.
;;; 2. Haz clic en cada lado que da a una calle.
;;; 3. Enter para dibujar.
;;;
;;; Funciona con terrenos cuadrados o irregulares. Unidades: metros.
;;; ============================================================

;;; ---------- Valores iniciales (puedes cambiarlos aqui) ----------
(if (null *pc-acera*) (setq *pc-acera* 0.70))   ; ancho de acera
(if (null *pc-calle*) (setq *pc-calle* 1.20))   ; ancho de calle
(if (null *pc-radio*) (setq *pc-radio* 0.50))   ; radio de esquinas
(if (null *pc-ext*)   (setq *pc-ext*   2.00))   ; cuanto sigue la calle
(if (null *pc-alt*)   (setq *pc-alt*   0.35))   ; altura de texto
(if (null *pc-nom*)   (setq *pc-nom*   "CALLE")); texto de la calle
(if (null *pc-cruce*) (setq *pc-cruce* "T"))    ; T, Cruz o Esquina
(if (null *pc-prin*)  (setq *pc-prin*  "Horizontal")) ; calle que pasa de largo
(if (null *pc-cotas*) (setq *pc-cotas* "Si"))   ; apartar cotas

;;; ---------- Vectores 2D ----------
(defun pc:2d (p) (list (float (car p)) (float (cadr p))))
(defun pc:mas (p v k)
  (list (+ (car p) (* k (car v))) (+ (cadr p) (* k (cadr v)))))
(defun pc:res (p q) (list (- (car p) (car q)) (- (cadr p) (cadr q))))
(defun pc:dot (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun pc:cruz (a b) (- (* (car a) (cadr b)) (* (cadr a) (car b))))
(defun pc:neg (v) (list (- (car v)) (- (cadr v))))
(defun pc:uni (p q / d)
  (setq d (distance p q))
  (list (/ (- (car q) (car p)) d) (/ (- (cadr q) (cadr p)) d)))
(defun pc:corte (p u q v)
  (inters p (pc:mas p u 1.0) q (pc:mas q v 1.0) nil))

;;; ---------- Terreno ----------
;; Quita puntos repetidos y alineados; deja sentido antihorario
(defun pc:limpiar (vs / r p n i a b c area otra)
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
      (if (< (abs (pc:cruz (pc:uni a b) (pc:uni b c))) 1e-4)
        (setq otra T r (pc:quitar i r)))
      (setq i (1+ i))))
  (setq area 0.0 n (length r) i 0)
  (while (< i n)
    (setq area (+ area (pc:cruz (nth i r) (nth (rem (1+ i) n) r))) i (1+ i)))
  (if (< area 0.0) (reverse r) r))

(defun pc:quitar (k lst / i r x)
  (setq i 0)
  (foreach x lst (if (/= i k) (setq r (cons x r))) (setq i (1+ i)))
  (reverse r))

(defun pc:vertices (e / ed tipo r x v arco)
  (setq ed (entget e) tipo (cdr (assoc 0 ed)))
  (if (= tipo "LWPOLYLINE")
    (foreach x ed
      (cond ((= (car x) 10)
             (setq r (cons (pc:2d (trans (list (cadr x) (caddr x)
                                               (cond ((cdr (assoc 38 ed))) (0.0)))
                                         e 0)) r)))
            ((and (= (car x) 42) (/= (cdr x) 0.0)) (setq arco T))))
    (progn
      (setq v (entnext e))
      (while (and v (= (cdr (assoc 0 (entget v))) "VERTEX"))
        (setq r (cons (pc:2d (trans (cdr (assoc 10 (entget v))) e 0)) r)
              v (entnext v)))))
  (if arco (princ "\nAviso: el terreno tiene arcos; se toman como lados rectos."))
  (reverse r))

(defun pc:pedir-puntos (/ p r u)
  (setq p (getpoint "\nPrimera esquina del terreno: "))
  (while p
    (setq r (cons p r))
    (if (cdr r) (grdraw (cadr r) p 2))
    (setq p (getpoint p "\nSiguiente esquina <Enter para cerrar>: ")))
  (setq u nil)
  (foreach p r (setq u (cons (pc:2d (trans p 1 0)) u)))
  u)

(defun pc:pedir-terreno (/ ss vs listo)
  (while (not listo)
    (princ "\nSelecciona la polilinea del terreno (haz clic en su borde) <Enter para marcar esquinas>: ")
    (setvar "ERRNO" 0)
    (setq ss (ssget "_+.:E:S" '((0 . "LWPOLYLINE,POLYLINE"))))
    (cond (ss (setq vs (pc:vertices (ssname ss 0)) listo T))
          ((= (getvar "ERRNO") 52) (setq vs (pc:pedir-puntos) listo T))
          (T (princ "\nAhi no hay una polilinea. Intenta de nuevo."))))
  vs)

;;; ---------- Lados ----------
(defun pc:pi (vs i) (nth (rem (+ i (* 2 (length vs))) (length vs)) vs))
(defun pc:dir (vs i) (pc:uni (pc:pi vs i) (pc:pi vs (1+ i))))
(defun pc:largo (vs i) (distance (pc:pi vs i) (pc:pi vs (1+ i))))

;; Un ochavo es un lado corto que corta la esquina entre dos lados
(defun pc:ochavo (vs j / d a b)
  (setq d (pc:dir vs j) a (pc:dir vs (1- j)) b (pc:dir vs (1+ j)))
  (and (> (length vs) 4)
       (< (pc:largo vs j) (* 0.40 (min (pc:largo vs (1- j)) (pc:largo vs (1+ j)))))
       (> (pc:cruz a d) 0.34) (> (pc:cruz d b) 0.34)
       (> (pc:dot a d) 0.17) (> (pc:dot d b) 0.17)))

(defun pc:dist-lado (p a b / u k)
  (setq u (pc:uni a b) k (pc:dot (pc:res p a) u))
  (setq k (max 0.0 (min k (distance a b))))
  (distance p (pc:mas a u k)))

(defun pc:lado-cercano (vs p / i n d dm im)
  (setq i 0 n (length vs))
  (while (< i n)
    (setq d (pc:dist-lado p (pc:pi vs i) (pc:pi vs (1+ i))))
    (if (or (null dm) (< d dm)) (setq dm d im i))
    (setq i (1+ i)))
  im)

;;; ---------- Datos de cada calle marcada: (lado acera calle nombre orden)
;;; ---------- Datos de calculo: (lado P Q u n acera calle nombre orden largo)
(defun pc:datos (vs s / u)
  (setq u (pc:dir vs (car s)))
  (list (car s) (pc:pi vs (car s)) (pc:pi vs (1+ (car s))) u
        (list (cadr u) (- (car u)))
        (nth 1 s) (nth 2 s) (nth 3 s) (nth 4 s) (pc:largo vs (car s))))
(defun pc:o1 (s) (pc:mas (nth 1 s) (nth 4 s) (nth 5 s)))
(defun pc:o2 (s) (pc:mas (nth 1 s) (nth 4 s) (+ (nth 5 s) (nth 6 s))))

(defun pc:vecino (i paso / j k)
  (setq j (rem (+ i paso nl) nl) k (rem (+ i paso paso nl nl) nl))
  (cond ((assoc j ds))
        ((and (/= k i) (pc:ochavo vs j)) (assoc k ds))))

;; T si la calle s pasa de largo frente a la calle w
(defun pc:principal (s w / a b)
  (cond ((= *pc-prin* "Horizontal")
         (setq a (abs (car (nth 3 s))) b (abs (car (nth 3 w)))))
        ((= *pc-prin* "Vertical")
         (setq a (abs (cadr (nth 3 s))) b (abs (cadr (nth 3 w)))))
        (T (setq a 0.0 b 0.0)))
  (if (equal a b 1e-3) (< (nth 8 s) (nth 8 w)) (> a b)))

;;; ---------- Calculo del trazo ----------
(defun pc:seg (p q b)
  (if (> (distance p q) 1e-6) (setq segs (cons (list p q b) segs))))
(defun pc:pon (i c p) (setq fin (cons (cons (+ (* 10 i) c) p) fin)))
(defun pc:da (i c) (cdr (assoc (+ (* 10 i) c) fin)))

;; Redondea la esquina x entre los rayos a y b. Agrega el arco y
;; devuelve (tangente-en-a tangente-en-b distancia)
(defun pc:redondeo (x a b r lmax / cs th tn d p q g)
  (setq cs (max -1.0 (min 1.0 (pc:dot a b)))
        th (atan (abs (pc:cruz a b)) cs)
        tn (/ (sin (* 0.5 th)) (max 1e-9 (cos (* 0.5 th))))
        r  (min r (* lmax tn))
        d  (if (> tn 1e-9) (/ r tn) 0.0)
        p  (pc:mas x a d) q (pc:mas x b d)
        g  (* 0.25 (- pi th))
        g  (/ (sin g) (cos g)))
  (if (> (pc:cruz a b) 0.0) (setq g (- g)))
  (pc:seg p q g)
  (list p q d))

;; Linea de corte entre pa y pb; d = direccion de la calle
(defun pc:quiebre (pa pb d / k w z m o)
  (setq k (pc:uni pa pb) w (distance pa pb) o *pc-alt*
        z (min (* 0.5 w) (* 2.0 *pc-alt*)) m (pc:mas pa k (* 0.5 w)))
  (setq cortes
    (cons (list (pc:mas pa k (- o))
                (pc:mas m k (* -0.5 z))
                (pc:mas (pc:mas m k (* -0.2 z)) d (* 0.5 z))
                (pc:mas (pc:mas m k (* 0.2 z)) d (* -0.5 z))
                (pc:mas m k (* 0.5 z))
                (pc:mas pb k o))
          cortes)))

;; Extremo sin calle vecina. fw = T si es el final del lado
(defun pc:libre (s fw / i v d j q n c1 c2 g p1 p2)
  (setq i (car s) n (nth 4 s)
        v (if fw (nth 2 s) (nth 1 s))
        d (if fw (nth 3 s) (pc:neg (nth 3 s)))
        j (if fw (1+ i) (1- i))
        q (pc:dir vs j)
        g (if fw (pc:cruz (nth 3 s) q) (pc:cruz q (nth 3 s)))
        c1 (if fw 3 1) c2 (if fw 4 2))
  (if (< g -0.34)
    ;; esquina entrante: la calle termina contra el lado vecino
    (setq p1 (pc:corte (pc:o1 s) d v q) p2 (pc:corte (pc:o2 s) d v q))
    (progn
      (setq q  (pc:mas v d *pc-ext*)
            p1 (pc:mas q n (nth 5 s))
            p2 (pc:mas q n (+ (nth 5 s) (nth 6 s))))
      (setq aceras (cons (list v q) aceras))
      (pc:quiebre q p2 d)))
  (pc:pon i c1 p1)
  (pc:pon i c2 p2))

;; Prolonga la calle s despues del cruce, en direccion d.
;; pa = punto en su linea cercana, pb = punto en la lejana (o nil)
(defun pc:prolongar (s d pa pb / k o1 e1 e2)
  (setq o1 (pc:o1 s) k (pc:dot (pc:res pa o1) d))
  (if pb (setq k (max k (pc:dot (pc:res pb o1) d))))
  (setq e1 (pc:mas o1 d (+ k *pc-ext*))
        e2 (pc:mas e1 (nth 4 s) (nth 6 s)))
  (pc:seg pa e1 0.0)
  (if pb (pc:seg pb e2 0.0))
  (pc:quiebre e1 e2 d)
  e2)

;; Encuentro del final de la calle s con el inicio de la calle w
(defun pc:encuentro (s w / u v is iw lm g tipo r f f2 f3 ri re)
  (setq u (nth 3 s) v (nth 3 w) is (car s) iw (car w) r *pc-radio*
        lm (* 0.45 (min (nth 9 s) (nth 9 w)))
        g (pc:cruz u v)
        tipo (if (or (<= g 0.0) (> (pc:dot u v) 0.82)) "Esquina" *pc-cruce*)
        ri r re r)
  (if (= tipo "Esquina")
    (if (> g 0.0)
      (setq re (+ r (min (nth 6 s) (nth 6 w))))
      (setq ri (+ r (min (nth 6 s) (nth 6 w))))))
  ;; bordillo junto al terreno
  (setq f (pc:redondeo (pc:corte (pc:o1 s) u (pc:o1 w) v) (pc:neg u) v ri lm))
  (pc:pon is 3 (car f))
  (pc:pon iw 1 (cadr f))
  (cond
    ((= tipo "Esquina")
     (setq f (pc:redondeo (pc:corte (pc:o2 s) u (pc:o2 w) v) (pc:neg u) v re lm))
     (pc:pon is 4 (car f))
     (pc:pon iw 2 (cadr f)))
    ((= tipo "Cruz")
     (setq f  (pc:redondeo (pc:corte (pc:o1 s) u (pc:o2 w) v) u v r lm)
           f2 (pc:redondeo (pc:corte (pc:o2 s) u (pc:o1 w) v) (pc:neg u) (pc:neg v) r lm)
           f3 (pc:redondeo (pc:corte (pc:o2 s) u (pc:o2 w) v) u (pc:neg v) r lm))
     (pc:pon iw 2 (cadr f))
     (pc:pon is 4 (car f2))
     (pc:prolongar s u (car f) (car f3))
     (pc:prolongar w (pc:neg v) (cadr f2) (cadr f3)))
    ((pc:principal s w)
     (setq f (pc:redondeo (pc:corte (pc:o1 s) u (pc:o2 w) v) u v r lm))
     (pc:pon iw 2 (cadr f))
     (pc:pon is 4 (pc:prolongar s u (car f) nil)))
    (T
     (setq f (pc:redondeo (pc:corte (pc:o2 s) u (pc:o1 w) v) (pc:neg u) (pc:neg v) r lm))
     (pc:pon is 4 (car f))
     (pc:pon iw 2 (pc:prolongar w (pc:neg v) (cadr f) nil)))))

;; Devuelve (segmentos lineas-de-acera cortes textos)
(defun pc:calcular (vs sts / nl ds fin segs aceras cortes textos s w i a c m g h)
  (setq nl (length vs))
  (foreach s sts (setq ds (cons (pc:datos vs s) ds)))
  (foreach s ds
    (if (setq w (pc:vecino (car s) 1)) (pc:encuentro s w) (pc:libre s T))
    (if (not (pc:vecino (car s) -1)) (pc:libre s nil)))
  (foreach s ds
    (setq i (car s) a (nth 5 s) c (nth 6 s))
    (pc:seg (pc:da i 1) (pc:da i 3) 0.0)
    (pc:seg (pc:da i 2) (pc:da i 4) 0.0)
    ;; textos, siempre legibles desde abajo o desde la derecha
    (setq m (pc:mas (nth 1 s) (nth 3 s) (* 0.5 (nth 9 s)))
          g (atan (cadr (nth 3 s)) (car (nth 3 s))))
    (if (< g 0.0) (setq g (+ g pi pi)))
    (cond ((> g (* pi 1.5556)) (setq g (- g pi pi)))
          ((> g (* pi 0.5556)) (setq g (- g pi))))
    (setq h (min *pc-alt* (* 0.6 a) (/ (nth 9 s) 5.0)))
    (setq textos (cons (list "ACERA" (pc:mas m (nth 4 s) (* 0.5 a)) h g) textos))
    (setq h (min (* 1.25 *pc-alt*) (* 0.6 c) (/ (nth 9 s) (max 1 (strlen (nth 7 s))))))
    (if (/= (nth 7 s) "")
      (setq textos (cons (list (nth 7 s) (pc:mas m (nth 4 s) (+ a (* 0.5 c))) h g) textos))))
  (list segs aceras cortes textos))

;;; ---------- Vista previa ----------
(defun pc:gr (p q col)
  (grdraw (trans (list (car p) (cadr p) 0.0) 0 1)
          (trans (list (car q) (cadr q) 0.0) 0 1) col))

(defun pc:previa (vs sts / r x i)
  (redraw)
  (if sts
    (progn
      (setq r (pc:calcular vs sts))
      (foreach x (car r) (pc:gr (car x) (cadr x) 3))
      (foreach x (cadr r) (pc:gr (car x) (cadr x) 3))
      (foreach x (caddr r)
        (setq i 0)
        (while (< i (1- (length x)))
          (pc:gr (nth i x) (nth (1+ i) x) 3) (setq i (1+ i))))
      (foreach x sts (pc:gr (pc:pi vs (car x)) (pc:pi vs (1+ (car x))) 1)))))

;;; ---------- Dibujo ----------
(defun pc:capa (n col)
  (if (not (tblsearch "LAYER" n))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 n) '(70 . 0)
                   (cons 62 col) '(6 . "Continuous")))))

;; pts = lista de (punto curvatura)
(defun pc:pline (pts cerrada capa / l x)
  (setq l (list (cons 70 (if cerrada 1 0)) (cons 90 (length pts))
                '(100 . "AcDbPolyline") (cons 8 capa)
                '(100 . "AcDbEntity") '(0 . "LWPOLYLINE")))
  (foreach x pts
    (setq l (cons (cons 42 (cadr x)) (cons (cons 10 (car x)) l))))
  (entmake (reverse l)))

(defun pc:volteado (s) (list (cadr s) (car s) (- (caddr s))))

;; Une los segmentos que se tocan para formar polilineas continuas
(defun pc:unir (segs / cad punta hay s resto vuelta r pts)
  (while segs
    (setq cad (list (car segs)) segs (cdr segs) vuelta 0)
    (while (< vuelta 2)
      (setq hay T)
      (while hay
        (setq hay nil resto nil punta (cadr (car cad)))
        (foreach s segs
          (cond (hay (setq resto (cons s resto)))
                ((equal (car s) punta 1e-6) (setq hay s))
                ((equal (cadr s) punta 1e-6) (setq hay (pc:volteado s)))
                (T (setq resto (cons s resto)))))
        (if hay (setq cad (cons hay cad) segs (reverse resto))))
      ;; al voltear, se sigue uniendo por el otro extremo
      (setq cad (mapcar 'pc:volteado (reverse cad)) vuelta (1+ vuelta)))
    (setq cad (reverse cad) pts nil)
    (foreach s cad (setq pts (cons (list (car s) (caddr s)) pts)))
    (if (and (> (length cad) 2) (equal (cadr (last cad)) (car (car cad)) 1e-6))
      (setq r (cons (list (reverse pts) T) r))
      (setq r (cons (list (reverse (cons (list (cadr (last cad)) 0.0) pts)) nil) r))))
  r)

(defun pc:texto (x / p)
  (setq p (list (car (cadr x)) (cadr (cadr x)) 0.0))
  (entmake (list '(0 . "TEXT") '(100 . "AcDbEntity") '(8 . "TEXTOS")
                 '(100 . "AcDbText") (cons 10 p) (cons 40 (caddr x))
                 (cons 1 (car x)) (cons 50 (cadddr x))
                 (cons 7 (getvar "TEXTSTYLE")) '(72 . 1) (cons 11 p)
                 '(100 . "AcDbText") '(73 . 2))))

(defun pc:dibujar (r / x p l)
  (pc:capa "CALLES" 7)
  (pc:capa "ACERAS" 8)
  (pc:capa "TEXTOS" 7)
  (foreach x (pc:unir (car r)) (pc:pline (car x) (cadr x) "CALLES"))
  (foreach x (cadr r)
    (pc:pline (list (list (car x) 0.0) (list (cadr x) 0.0)) nil "ACERAS"))
  (foreach x (caddr r)
    (setq l nil)
    (foreach p x (setq l (cons (list p 0.0) l)))
    (pc:pline (reverse l) nil "CALLES"))
  (foreach x (cadddr r) (pc:texto x)))

;;; ---------- Cotas: las aparta para que no queden sobre la calle ----------
(defun pc:cotas (vs sts / ss i e ed s d tipo g lst dm mov n x p nuevo fl)
  (setq n 0)
  (if (setq ss (ssget "_X" (list '(0 . "DIMENSION") (cons 410 (getvar "CTAB")))))
    (foreach x sts
      (setq s (pc:datos vs x) lst nil dm nil i 0 mov (+ (nth 5 s) (nth 6 s)))
      (while (< i (sslength ss))
        (setq e (ssname ss i) ed (entget e) i (1+ i)
              fl (cdr (assoc 70 ed)) tipo (logand fl 7))
        (if (< tipo 2)
          (progn
            (setq g (if (= tipo 0)
                      (cdr (assoc 50 ed))
                      (angle (pc:2d (cdr (assoc 13 ed))) (pc:2d (cdr (assoc 14 ed)))))
                  d (pc:alt s (cdr (assoc 10 ed))))
            (if (and (< (abs (pc:cruz (list (cos g) (sin g)) (nth 3 s))) 0.02)
                     (> d 0.001)
                     (pc:en-lado s (cdr (assoc 13 ed)) d)
                     (pc:en-lado s (cdr (assoc 14 ed)) d))
              (progn (setq lst (cons e lst))
                     (if (or (null dm) (< d dm)) (setq dm d)))))))
      (if (and dm (< dm (+ mov (* 0.5 *pc-alt*))))
        (foreach e lst
          (setq ed (entget e) p (cdr (assoc 10 ed))
                nuevo (pc:correr p (nth 4 s) mov)
                ed (subst (cons 10 nuevo) (assoc 10 ed) ed))
          (if (= 128 (logand 128 (cdr (assoc 70 ed))))
            (setq ed (subst (cons 11 (pc:correr (cdr (assoc 11 ed)) (nth 4 s) mov))
                            (assoc 11 ed) ed)))
          (if (entmod ed) (progn (entupd e) (setq n (1+ n))))))))
  n)
(defun pc:correr (p v k)
  (list (+ (car p) (* k (car v))) (+ (cadr p) (* k (cadr v))) (caddr p)))
(defun pc:alt (s p) (pc:dot (pc:res (pc:2d p) (nth 1 s)) (nth 4 s)))
(defun pc:en-lado (s p d / k h tol)
  (setq k (pc:dot (pc:res (pc:2d p) (nth 1 s)) (nth 3 s))
        h (pc:alt s p) tol (* 0.02 (nth 9 s)))
  (and (> k (- tol)) (< k (+ (nth 9 s) tol)) (<= h (min d (nth 5 s)))))

;;; ---------- Preguntas ----------
(defun pc:num (msg val cero / r)
  (initget (if cero 4 6))
  (setq r (getreal (strcat "\n" msg " <" (rtos val 2 2) ">: ")))
  (if r r val))
(defun pc:op (msg ops val / r)
  (initget ops)
  (setq r (getkword (strcat "\n" msg " <" val ">: ")))
  (if r r val))

(defun pc:configurar (/ r)
  (setq *pc-acera* (pc:num "Ancho de acera" *pc-acera* nil)
        *pc-calle* (pc:num "Ancho de calle" *pc-calle* nil)
        r (getstring T (strcat "\nTexto de la calle <" *pc-nom* ">: ")))
  (if (/= r "") (setq *pc-nom* r))
  (setq *pc-radio* (pc:num "Radio de las esquinas (0 = recta)" *pc-radio* T)
        *pc-ext*   (pc:num "Cuanto se prolonga la calle fuera del terreno" *pc-ext* nil)
        *pc-alt*   (pc:num "Altura de texto" *pc-alt* nil)
        *pc-cruce* (pc:op "Encuentro de calles [T/Cruz/Esquina]" "T Cruz Esquina" *pc-cruce*))
  (if (= *pc-cruce* "T")
    (setq *pc-prin* (pc:op "Calle que pasa de largo [Horizontal/Vertical/Primera]"
                           "Horizontal Vertical Primera" *pc-prin*)))
  (setq *pc-cotas* (pc:op "Apartar las cotas que estorban [Si/No]" "Si No" *pc-cotas*))
  (princ "\nEl ancho y el texto nuevos se usan en los lados que marques desde ahora."))

;;; ---------- Comando ----------
(defun c:PLANOCALLES (/ *error* osm ech vs sts p i x sigue r n orden nuevos)
  (defun *error* (msg)
    (if osm (setvar "OSMODE" osm))
    (if ech (setvar "CMDECHO" ech))
    (redraw)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*")))
      (princ (strcat "\nError en PLANOCALLES: " msg)))
    (princ))
  (setq vs (pc:pedir-terreno))
  (if vs (setq vs (pc:limpiar vs)))
  (if (or (null vs) (< (length vs) 3))
    (princ "\nEl terreno necesita al menos 3 esquinas.")
    (progn
      (setq *pc-acera* (pc:num "Ancho de acera" *pc-acera* nil)
            *pc-calle* (pc:num "Ancho de calle" *pc-calle* nil)
            osm (getvar "OSMODE") ech (getvar "CMDECHO") sigue T orden 0)
      (setvar "OSMODE" 0)
      (princ "\nMarca cada lado con calle. Otro clic en el mismo lado la quita.")
      (while sigue
        (initget "Todos Configurar Borrar")
        (setq p (getpoint "\nClic en un lado con calle [Todos/Configurar/Borrar] <Enter = dibujar>: "))
        (cond
          ((null p) (setq sigue nil))
          ((= p "Borrar") (setq sts nil))
          ((= p "Configurar") (pc:configurar))
          ((= p "Todos")
           (setq i 0)
           (while (< i (length vs))
             (if (and (not (assoc i sts)) (not (pc:ochavo vs i)))
               (setq orden (1+ orden)
                     sts (cons (list i *pc-acera* *pc-calle* *pc-nom* orden) sts)))
             (setq i (1+ i))))
          (T
           (setq i (pc:lado-cercano vs (pc:2d (trans p 1 0))))
           (if (assoc i sts)
             (progn
               (setq nuevos nil)
               (foreach x sts (if (/= (car x) i) (setq nuevos (cons x nuevos))))
               (setq sts (reverse nuevos)))
             (setq orden (1+ orden)
                   sts (cons (list i *pc-acera* *pc-calle* *pc-nom* orden) sts)))))
        (pc:previa vs sts))
      (redraw)
      (setvar "OSMODE" osm)
      (if (null sts)
        (princ "\nNo se marco ningun lado; no se dibujo nada.")
        (progn
          (setq r (pc:calcular vs sts) n 0)
          (setvar "CMDECHO" 0)
          (command "_.UNDO" "_Begin")
          (pc:dibujar r)
          (if (= *pc-cotas* "Si") (setq n (pc:cotas vs sts)))
          (command "_.UNDO" "_End")
          (setvar "CMDECHO" ech)
          (princ (strcat "\nListo: " (itoa (length sts)) " calle(s) dibujada(s), "
                         (itoa n) " cota(s) apartada(s)."))))))
  (princ))

(princ "\nPLANOCALLES cargado. Escribe PLANOCALLES para empezar.")
(princ)
