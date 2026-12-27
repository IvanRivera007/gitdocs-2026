;; AREASVERSION5.lsp
;; Convierte una planta normal en un plano de areas acotado y lo guarda en PDF.
;; Hoja 1: terreno, area construida, areas libres, cotas y cuadro de areas.
;; Hoja 2: copia con AL en las areas libres (rayado rojo invertido) y #N en lo construido.
;; Dibujo en metros: 1 unidad = 1 m. No modifica el plano original.
;;
;; Uso: APPLOAD, cargar este archivo y escribir AREASVERSION5 (en la pestana Model).
;; Las esquinas se tocan en la CARA EXTERNA de los muros, no en los ejes.

(vl-load-com)

;; ---------- VALORES QUE PUEDES CAMBIAR (en mm sobre el papel) ----------
(setq *al-papel*  "OFICIO"          ; texto que debe contener el nombre del papel
      *al-ancho*  200.0             ; ancho del marco
      *al-alto*   314.0             ; alto del marco
      *al-texto*  2.5               ; altura de textos y cotas
      *al-estilo* "monochrome.ctb") ; tabla de plumillas

;; ---------- GEOMETRIA ----------
(defun al:x (p) (car p))
(defun al:y (p) (cadr p))
(defun al:minx (l) (apply 'min (mapcar 'car l)))
(defun al:maxx (l) (apply 'max (mapcar 'car l)))
(defun al:miny (l) (apply 'min (mapcar 'cadr l)))
(defun al:maxy (l) (apply 'max (mapcar 'cadr l)))
(defun al:red (n) (/ (fix (+ (* n 100.0) 0.5)) 100.0))     ; redondea a 2 decimales

(defun al:areasig (l / s a b i n)                          ; area con signo
  (setq s 0.0 i 0 n (length l))
  (while (< i n)
    (setq a (nth i l)
          b (nth (rem (1+ i) n) l)
          s (+ s (- (* (car a) (cadr b)) (* (car b) (cadr a))))
          i (1+ i)))
  (/ s 2.0))

(defun al:rectp (l)                                        ; rectangulo sin giro?
  (and (= 4 (length l))
       (equal (abs (al:areasig l))
              (* (- (al:maxx l) (al:minx l)) (- (al:maxy l) (al:miny l)))
              1e-6)))

(defun al:dentro (p l / i n a b r)                         ; punto dentro del poligono?
  (setq i 0 n (length l) r nil)
  (while (< i n)
    (setq a (nth i l) b (nth (rem (1+ i) n) l))
    (if (and (if (> (cadr a) (cadr p)) (<= (cadr b) (cadr p)) (> (cadr b) (cadr p)))
             (< (car p)
                (+ (car a)
                   (/ (* (- (car b) (car a)) (- (cadr p) (cadr a)))
                      (- (cadr b) (cadr a))))))
      (setq r (not r)))
    (setq i (1+ i)))
  r)

;; ---------- PEDIR ESQUINAS ----------
;; 2 puntos = rectangulo (esquinas opuestas). 3 o mas = poligono.
(defun al:puntos (msg / p l a b)
  (if (setq p (getpoint msg))
    (progn
      (setq l (list p))
      (while (setq p (getpoint (car l)
                       "\n  Esquina opuesta o siguiente esquina <Enter = terminar>: "))
        (setq l (cons p l)))
      (setq l (reverse l))
      (if (= 2 (length l))
        (setq a (car l)
              b (cadr l)
              l (list (list (car a) (cadr a) 0.0) (list (car b) (cadr a) 0.0)
                      (list (car b) (cadr b) 0.0) (list (car a) (cadr b) 0.0))))
      (setq l (mapcar '(lambda (q) (setq q (trans q 1 0)) (list (car q) (cadr q))) l))
      (if (or (< (length l) 3) (< (abs (al:areasig l)) 0.001))
        (progn (princ "\n  Faltan esquinas o el area es cero. Repite.")
               (al:puntos msg))
        l))))

;; ---------- CREAR OBJETOS ----------
(defun al:capa (nom col rgb)
  (if (not (tblsearch "LAYER" nom))
    (entmake
      (append
        (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
              '(100 . "AcDbLayerTableRecord") (cons 2 nom) '(70 . 0) (cons 62 col))
        (if rgb (list (cons 420 rgb)))
        '((6 . "Continuous"))))))

(defun al:estilos (/ )
  (if (not (tblsearch "STYLE" "AL_ARIAL"))
    (entmake
      '((0 . "STYLE") (100 . "AcDbSymbolTableRecord") (100 . "AcDbTextStyleTableRecord")
        (2 . "AL_ARIAL") (70 . 0) (40 . 0.0) (41 . 1.0) (50 . 0.0) (71 . 0)
        (42 . 2.5) (3 . "arial.ttf") (4 . ""))))
  (setq destilo (strcat "AL_" (itoa esc)))                 ; un estilo de cota por escala
  (if (not (tblsearch "DIMSTYLE" destilo))
    (entmake
      (list '(0 . "DIMSTYLE") '(100 . "AcDbSymbolTableRecord")
            '(100 . "AcDbDimStyleTableRecord") (cons 2 destilo) '(70 . 0)
            '(40 . 1.0)                                    ; escala general
            (cons 41 (* 1.5 k))                            ; tamano del punto
            (cons 42 (* 1.5 k))                            ; separacion de la linea
            (cons 44 (* 1.5 k))                            ; extension de la linea
            (cons 140 (* *al-texto* k))                    ; altura del texto
            (cons 147 (* 0.8 k))                           ; espacio alrededor del texto
            '(144 . 1.0) '(73 . 0) '(74 . 0) '(77 . 1) '(78 . 0)
            '(172 . 1) '(271 . 2) '(277 . 2) '(278 . 46)   ; 2 decimales con punto
            (cons 340 (tblobjname "STYLE" "AL_ARIAL"))))))

(defun al:poli (l capa ancho)
  (entmakex
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 capa)
            '(100 . "AcDbPolyline") (cons 90 (length l)) '(70 . 1) (cons 43 ancho))
      (mapcar '(lambda (p) (list 10 (car p) (cadr p))) l))))

(defun al:rect (x1 y1 x2 y2 capa)
  (al:poli (list (list x1 y1) (list x2 y1) (list x2 y2) (list x1 y2)) capa 0.0))

(defun al:lazo (ent / a)                                   ; borde para un rayado
  (setq a (vlax-make-safearray vlax-vbObject '(0 . 0)))
  (vlax-safearray-put-element a 0 (vlax-ename->vla-object ent))
  (vlax-make-variant a))

;; angulo en radianes; huecos = lista de bordes que quedan sin rayar
(defun al:rayado (ent patron escala angulo capa huecos asoc / h)
  (setq h (vla-AddHatch ms 1 patron (if asoc :vlax-true :vlax-false)))
  (vla-AppendOuterLoop h (al:lazo ent))
  (foreach e huecos (vla-AppendInnerLoop h (al:lazo e)))
  (vla-put-Layer h capa)
  (if (/= patron "SOLID")
    (progn (vla-put-PatternScale h escala)
           (vla-put-PatternAngle h angulo)))
  (vla-Evaluate h))

;; Raya lo construido por franjas, sin tocar las areas libres (todo rectangular)
(defun al:franjas (terr libres / ys ya yb ym x tramos e)
  (setq ys (list (al:miny terr) (al:maxy terr)))
  (foreach a libres
    (setq ys (cons (max (al:miny terr) (al:miny a))
                   (cons (min (al:maxy terr) (al:maxy a)) ys))))
  (setq ys (vl-sort ys '<))
  (while (cdr ys)
    (setq ya (car ys) yb (cadr ys) ym (/ (+ ya yb) 2.0) tramos nil)
    (if (> (- yb ya) 0.001)
      (progn
        (foreach a libres                                  ; areas que cruzan esta franja
          (if (and (< (al:miny a) ym) (> (al:maxy a) ym))
            (setq tramos (cons (list (al:minx a) (al:maxx a)) tramos))))
        (setq tramos (vl-sort tramos '(lambda (p q) (< (car p) (car q))))
              tramos (append tramos (list (list (al:maxx terr) (al:maxx terr))))
              x (al:minx terr))
        (foreach v tramos
          (if (> (- (car v) x) 0.001)
            (progn
              (setq e (al:rect x ya (car v) yb "AL_CONSTRUIDO"))
              (al:rayado e "ANSI31" k 0.0 "AL_CONSTRUIDO" nil nil)
              (entdel e)))                                 ; borra el borde auxiliar
          (setq x (max x (cadr v))))))
    (setq ys (cdr ys))))

;; just: 0 = izquierda, 1 = centro, 2 = derecha
(defun al:texto (x y alto just txt)
  (entmake
    (list '(0 . "TEXT") '(8 . "AL_TEXTOS") '(7 . "AL_ARIAL")
          (list 10 x y 0.0) (list 11 x y 0.0) (cons 40 alto) (cons 1 txt)
          (cons 72 just) '(73 . 2))))

(defun al:rotulo (p alto txt / m)                          ; texto con fondo
  (setq m (vla-AddMText ms (vlax-3d-point (list (car p) (cadr p) 0.0)) 0.0 txt))
  (vla-put-Layer m "AL_TEXTOS")
  (vla-put-StyleName m "AL_ARIAL")
  (vla-put-Height m alto)
  (vla-put-AttachmentPoint m 5)                            ; centrado
  (vla-put-InsertionPoint m (vlax-3d-point (list (car p) (cadr p) 0.0)))
  (vl-catch-all-apply 'vla-put-BackgroundFill (list m :vlax-true)))

(defun al:cota (p1 p2 pt / d)
  (if (> (distance p1 p2) 0.005)
    (progn
      (setq d (vla-AddDimAligned ms
                (vlax-3d-point (list (car p1) (cadr p1) 0.0))
                (vlax-3d-point (list (car p2) (cadr p2) 0.0))
                (vlax-3d-point (list (car pt) (cadr pt) 0.0))))
      (vla-put-Layer d "AL_COTAS")
      (vla-put-StyleName d destilo)
      (vl-catch-all-apply 'vla-put-Arrowhead1Type (list d 3))   ; 3 = punto
      (vl-catch-all-apply 'vla-put-Arrowhead2Type (list d 3)))))

;; Cota de un lado: dist > 0 hacia afuera, dist < 0 hacia adentro
(defun al:lado (a b signo dist / ang m)
  (setq ang (+ (angle a b) (if (> signo 0) (- (/ pi 2.0)) (/ pi 2.0)))
        m   (list (/ (+ (car a) (car b)) 2.0) (/ (+ (cadr a) (cadr b)) 2.0)))
  (al:cota a b (polar m ang dist)))

(defun al:lados (l dist cuantos / i n s)
  (setq i 0 n (length l) s (al:areasig l))
  (while (< i (min n cuantos))
    (al:lado (nth i l) (nth (rem (1+ i) n) l) s dist)
    (setq i (1+ i))))

;; ---------- CADENAS DE COTAS ----------
;; Reparte los tramos (a b) en filas, sin que uno corte a otro.
(defun al:libre-en-fila (tr fila / ok)
  (setq ok T)
  (foreach f fila
    (if (or (and (> (car f) (+ (car tr) 0.005)) (< (car f) (- (cadr tr) 0.005)))
            (and (> (cadr f) (+ (car tr) 0.005)) (< (cadr f) (- (cadr tr) 0.005)))
            (and (> (car tr) (+ (car f) 0.005)) (< (car tr) (- (cadr f) 0.005)))
            (and (> (cadr tr) (+ (car f) 0.005)) (< (cadr tr) (- (cadr f) 0.005))))
      (setq ok nil)))
  ok)

(defun al:filas (tramos / filas nuevas puesto)
  (foreach tr tramos
    (setq puesto nil nuevas nil)
    (foreach f filas
      (if (and (not puesto) (al:libre-en-fila tr f))
        (setq f (cons tr f) puesto T))
      (setq nuevas (cons f nuevas)))
    (setq filas (reverse nuevas))
    (if (not puesto) (setq filas (append filas (list (list tr))))))
  filas)

(defun al:cortes (fila ini fin / l r)                      ; coordenadas sin repetir
  (setq l (list ini fin))
  (foreach f fila (setq l (cons (car f) (cons (cadr f) l))))
  (setq l (vl-sort l '<))
  (foreach v l
    (if (or (null r) (> (- v (car r)) 0.005)) (setq r (cons v r))))
  (reverse r))

;; lado: "S" arriba, "I" abajo, "Z" izquierda, "D" derecha
(defun al:cadena (tramos lado x1 y1 x2 y2 total / d filas c)
  (setq d (* 9.0 k) filas (al:filas tramos))
  (if total (setq filas (append filas (list nil))))        ; ultima fila: medida total
  (foreach f filas
    (setq c (if (member lado '("S" "I")) (al:cortes f x1 x2) (al:cortes f y1 y2)))
    (while (cdr c)
      (cond
        ((= lado "S") (al:cota (list (car c) y2) (list (cadr c) y2) (list (car c) (+ y2 d))))
        ((= lado "I") (al:cota (list (car c) y1) (list (cadr c) y1) (list (car c) (- y1 d))))
        ((= lado "Z") (al:cota (list x1 (car c)) (list x1 (cadr c)) (list (- x1 d) (car c))))
        ((= lado "D") (al:cota (list x2 (car c)) (list x2 (cadr c)) (list (+ x2 d) (car c)))))
      (setq c (cdr c)))
    (setq d (+ d (* 7.0 k)))))

;; ---------- LUGAR PARA EL ROTULO DE LO CONSTRUIDO ----------
(defun al:hueco (terr libres / x1 y1 dx dy i j p s mejor mp)
  (setq x1 (al:minx terr) y1 (al:miny terr)
        dx (/ (- (al:maxx terr) x1) 40.0)
        dy (/ (- (al:maxy terr) y1) 40.0)
        i 1 mejor -1e9 mp (list x1 y1))
  (while (< i 40)
    (setq j 1)
    (while (< j 40)
      (setq p (list (+ x1 (* i dx)) (+ y1 (* j dy))))
      (if (al:dentro p terr)
        (progn
          (setq s (min (/ (min (* i dx) (* (- 40 i) dx)) 2.5) (* j dy) (* (- 40 j) dy)))
          (foreach a libres
            (setq s (min s
                      (max (/ (max (- (al:minx a) (car p)) (- (car p) (al:maxx a))) 2.5)
                           (max (- (al:miny a) (cadr p)) (- (cadr p) (al:maxy a)))))))
          (if (> s (+ mejor 1e-6)) (setq mejor s mp p))))
      (setq j (1+ j)))
    (setq i (1+ i)))
  (setq holgura mejor)                                     ; espacio libre alrededor
  mp)

;; ---------- UNA HOJA COMPLETA ----------
;; copia = nil: verde, nombres, m2 y cuadro de areas
;; copia = T  : rayado rojo invertido con AL, y #N en lo construido
(defun al:hoja (sx copia terr libres sup inf izq der x1 y1 x2 y2
                / ox oy i y nom tmp filas bordes holgura)
  ;; Mover las esquinas a la hoja
  (setq ox (- (+ sx (* k (/ *al-ancho* 2.0))) (/ (+ x1 x2) 2.0))
        oy (- (+ sy (* k (/ (+ *al-alto* tablah 32.0) 2.0))) (/ (+ y1 y2) 2.0))
        terr   (mapcar '(lambda (p) (list (+ (car p) ox) (+ (cadr p) oy))) terr)
        libres (mapcar '(lambda (a)
                          (mapcar '(lambda (p) (list (+ (car p) ox) (+ (cadr p) oy))) a))
                       libres)
        sup (mapcar '(lambda (v) (list (+ (car v) ox) (+ (cadr v) ox))) sup)
        inf (mapcar '(lambda (v) (list (+ (car v) ox) (+ (cadr v) ox))) inf)
        izq (mapcar '(lambda (v) (list (+ (car v) oy) (+ (cadr v) oy))) izq)
        der (mapcar '(lambda (v) (list (+ (car v) oy) (+ (cadr v) oy))) der)
        x1 (+ x1 ox) x2 (+ x2 ox) y1 (+ y1 oy) y2 (+ y2 oy))

  ;; Marco, terreno y areas libres
  (al:rect sx sy (+ sx (* k *al-ancho*)) (+ sy (* k *al-alto*)) "AL_MARCO")
  (setq tmp (al:poli terr "AL_LINDERO" (* 0.5 k)))
  (if copia
    (progn
      (foreach a libres
        (setq bordes (cons (al:poli a "AL_TEXTOS" (* 0.3 k)) bordes))
        (al:rayado (car bordes) "ANSI31" k (/ pi 2.0) "AL_LIBRE_ROJO" nil T))
      (if todos
        (al:franjas terr libres)
        (al:rayado tmp "ANSI31" k 0.0 "AL_CONSTRUIDO" bordes nil)))
    (progn
      (al:rayado tmp "ANSI31" k 0.0 "AL_CONSTRUIDO" nil T)
      (foreach a libres
        (al:rayado (al:poli a "AL_LIBRE" 0.0) "SOLID" 1.0 0.0 "AL_LIBRE" nil T)
        (al:poli a "AL_TEXTOS" (* 0.3 k)))))

  ;; Cotas
  (if todos
    (progn
      (al:cadena sup "S" x1 y1 x2 y2 T)
      (al:cadena izq "Z" x1 y1 x2 y2 T)
      (al:cadena inf "I" x1 y1 x2 y2 nil)
      (al:cadena der "D" x1 y1 x2 y2 nil))
    (progn
      (al:lados terr (* 10.0 k) 999)
      (foreach a libres (al:lados a (* 5.0 k) (if (al:rectp a) 2 999)))))

  ;; Rotulos
  (if copia
    (progn
      (foreach a libres
        (al:rotulo (list (/ (+ (al:minx a) (al:maxx a)) 2.0)
                         (/ (+ (al:miny a) (al:maxy a)) 2.0))
                   (min (* 5.0 k)
                        (/ (- (al:maxx a) (al:minx a)) 3.5)
                        (/ (- (al:maxy a) (al:miny a)) 2.5))
                   "AL"))
      (setq tmp (al:hueco terr libres))
      (al:rotulo tmp (min (* 10.0 k) holgura) "#N"))
    (progn
  (setq i 0)
  (foreach a libres
    (setq nom (nth i nombres)
          tmp (min (* *al-texto* k)
                   (/ (- (al:maxx a) (al:minx a)) (* 0.95 (max 9 (strlen nom))))
                   (/ (- (al:maxy a) (al:miny a)) 4.5)))
    (al:rotulo (list (/ (+ (al:minx a) (al:maxx a)) 2.0)
                     (/ (+ (al:miny a) (al:maxy a)) 2.0))
               tmp
               (strcat nom "\\P" (rtos (nth i areas) 2 2) " m2"))
    (setq i (1+ i)))
  (al:rotulo (al:hueco terr libres) (* *al-texto* k)
             (strcat "AREA CONSTRUIDA\\P" (rtos acon 2 2) " m2"))))

  ;; Titulo
  (setq y (+ sy (* k (+ tablah 22.0))))
  (al:texto (+ sx (* k 100.0)) y (* 5.0 k) 1 (strcase titulo))
  (al:texto (+ sx (* k 100.0)) (- y (* 7.0 k)) (* 3.0 k) 1
            (strcat "ESC: 1 : " (itoa esc)))
  ;; Cuadro de areas
  (if (not copia) (progn
  (setq filas (list (list "CUADRO DE AREAS" "") (list "TERRENO" (strcat (rtos aterr 2 2) " m2")))
        i 0)
  (foreach a libres
    (setq filas
      (append filas
        (list (list
          (if (al:rectp a)
            (strcat (nth i nombres) "  (" (rtos (- (al:maxx a) (al:minx a)) 2 2)
                    " x " (rtos (- (al:maxy a) (al:miny a)) 2 2) ")")
            (nth i nombres))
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
    (al:rect (+ sx (* k 30.0)) (- y (* k 6.0)) (+ sx (* k 170.0)) y "AL_MARCO")
    (if (= "" (cadr f))
      (al:texto (+ sx (* k 100.0)) (- y (* k 3.0)) (* 2.8 k) 1 (car f))
      (progn
        (al:texto (+ sx (* k 33.0))  (- y (* k 3.0)) (* 2.3 k) 0 (car f))
        (al:texto (+ sx (* k 167.0)) (- y (* k 3.0)) (* 2.3 k) 2 (cadr f))))
    (setq y (- y (* k 6.0)))))))

;; ---------- PDF ----------
(defun al:pt2 (p / a)
  (setq p (trans (list (car p) (cadr p) 0.0) 0 2)
        a (vlax-make-safearray vlax-vbDouble '(0 . 1)))
  (vlax-safearray-fill a (list (car p) (cadr p)))
  (vlax-make-variant a))

(defun al:pdf (p1 p2 ruta / lay papel w h)
  (setq lay (vla-get-Layout ms))
  (vla-put-ConfigName lay "DWG To PDF.pc3")
  (vla-RefreshPlotDeviceInfo lay)
  (foreach n (vlax-safearray->list (vlax-variant-value (vla-GetCanonicalMediaNames lay)))
    (if (and (null papel)
             (wcmatch (strcase (vla-GetLocaleMediaName lay n))
                      (strcat "*" (strcase *al-papel*) "*")))
      (setq papel n)))
  (if (null papel)
    (progn
      (princ (strcat "\nNo encontre el papel " *al-papel*
                     " en DWG To PDF.pc3. El plano si quedo dibujado: sacalo con PLOT."))
      nil)
    (progn
      (vla-put-CanonicalMediaName lay papel)
      (vla-put-PaperUnits lay 1)                           ; milimetros
      (vla-GetPaperSize lay 'w 'h)
      (vla-put-PlotRotation lay (if (> w h) 1 0))          ; siempre vertical
      (vla-SetWindowToPlot lay (al:pt2 p1) (al:pt2 p2))
      (vla-put-PlotType lay 4)                             ; ventana
      (vla-put-UseStandardScale lay :vlax-false)
      (vla-SetCustomScale lay 1.0 k)                       ; 1 mm = k metros
      (vla-put-CenterPlot lay :vlax-true)
      (vl-catch-all-apply 'vla-put-StyleSheet (list lay *al-estilo*))
      (vla-put-PlotWithPlotStyles lay :vlax-true)
      (setvar "BACKGROUNDPLOT" 0)
      (= :vlax-true (vla-PlotToFile (vla-get-Plot doc) ruta)))))

(defun al:guardar (sx ruta / r)
  (setq r (vl-catch-all-apply 'al:pdf
            (list (list sx sy)
                  (list (+ sx (* k *al-ancho*)) (+ sy (* k *al-alto*)))
                  ruta)))
  (cond
    ((vl-catch-all-error-p r)
      (princ (strcat "\nEl plano quedo dibujado, pero fallo el PDF: "
                     (vl-catch-all-error-message r))))
    (r (princ (strcat "\nPDF guardado: " ruta)))
    (T (princ (strcat "\nNo se creo " ruta ". Puedes sacarlo con PLOT.")))))

;; ---------- COMANDO ----------
(defun c:AREASVERSION5 (/ *error* doc ms viejos terr libres nombres l nom titulo niv esc k
                       destilo aterr areas alib acon x1 y1 x2 y2 w h sup inf izq der todos
                       tablah margen sx sx2 sy ruta tmp n i q tol mal)

  (defun *error* (msg)
    (foreach v viejos (setvar (car v) (cdr v)))
    (if doc (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*ANULA*,*SALIR*")))
      (princ (strcat "\nError: " msg)))
    (princ))

  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object))
        ms  (vla-get-ModelSpace doc)
        viejos (mapcar '(lambda (v) (cons v (getvar v)))
                       '("OSMODE" "CMDECHO" "BACKGROUNDPLOT" "CECOLOR" "CELTYPE" "CELWEIGHT")))
  (vla-StartUndoMark doc)
  (setvar "CECOLOR" "BYLAYER")                             ; cada objeto toma el color de su capa
  (setvar "CELTYPE" "BYLAYER")
  (setvar "CELWEIGHT" -1)

  (cond
    ((= 0 (getvar "TILEMODE"))
      (princ "\nPasate a la pestana Model y vuelve a escribir AREASVERSION5."))

    ;; 1. Terreno
    ((progn
       (setvar "OSMODE" 33)                                ; ENDpoint + INTersection
       (princ "\nToca las esquinas en la CARA EXTERNA del muro, no en el eje.")
       (null (setq terr (al:puntos "\nTERRENO - primera esquina: "))))
      (princ "\nNo se marco el terreno."))

    (T
      ;; 2. Areas libres
      (setq n 1)
      (while (setq l (al:puntos
                       (strcat "\nAREA LIBRE " (itoa n)
                               " - primera esquina <Enter = no hay mas>: ")))
        (setq nom (getstring T (strcat "\n  Nombre <AREA VERDE " (itoa n) ">: ")))
        (if (= nom "") (setq nom (strcat "AREA VERDE " (itoa n))))
        (setq libres  (append libres (list l))
              nombres (append nombres (list (strcase nom)))
              n       (1+ n)))

      ;; 3. Datos del plano
      (setq titulo (getstring T "\nTitulo <PLANTA DE AREAS - NIVEL 1>: "))
      (if (= titulo "") (setq titulo "PLANTA DE AREAS - NIVEL 1"))
      (initget 6)
      (if (null (setq niv (getint "\nCuantos niveles tienen estas mismas areas <1>: ")))
        (setq niv 1))

      ;; 4. Revisar y calcular (todo sale de los valores a 2 decimales)
      (setq tol 0.01
            x1 (al:minx terr) y1 (al:miny terr)
            x2 (al:maxx terr) y2 (al:maxy terr))
      (foreach a libres
        (if (or (< (al:minx a) (- x1 tol)) (> (al:maxx a) (+ x2 tol))
                (< (al:miny a) (- y1 tol)) (> (al:maxy a) (+ y2 tol)))
          (setq mal "Un area libre se sale del terreno.")))
      (setq i 0)
      (while (< i (length libres))
        (setq l (nth i libres) n (1+ i))
        (while (< n (length libres))
          (setq q (nth n libres))
          (if (and (al:rectp l) (al:rectp q)
                   (> (- (min (al:maxx l) (al:maxx q)) (max (al:minx l) (al:minx q))) tol)
                   (> (- (min (al:maxy l) (al:maxy q)) (max (al:miny l) (al:miny q))) tol))
            (setq mal "Dos areas libres estan una encima de la otra."))
          (setq n (1+ n)))
        (setq i (1+ i)))
      (setq aterr (al:red (abs (al:areasig terr)))
            areas (mapcar '(lambda (a) (al:red (abs (al:areasig a)))) libres)
            alib  (apply '+ (cons 0.0 areas))
            acon  (- aterr alib))
      (if (<= acon 0.0) (setq mal "Las areas libres son mayores que el terreno."))

      (if mal
        (princ (strcat "\n" mal " Vuelve a escribir AREASVERSION5 y revisa las esquinas."))
        (progn
          ;; 5. Repartir las cotas en los cuatro lados
          (setq todos (al:rectp terr))
          (foreach a libres (if (not (al:rectp a)) (setq todos nil)))
          (if todos
            (foreach a libres
              (setq l (list (al:minx a) (al:maxx a))
                    q (list (al:miny a) (al:maxy a)))
              (if (< (- y2 (al:maxy a)) tol)
                (setq sup (append sup (list l)))
                (setq inf (append inf (list l))))
              (if (< (- (al:minx a) x1) tol)
                (setq izq (append izq (list q)))
                (setq der (append der (list q))))))

          ;; 6. Escala: la primera donde cabe el plano
          (setq w (- x2 x1) h (- y2 y1)
                margen (* 2.0 (+ 14.0 (* 7.0 (1+ (max (length (al:filas sup)) (length (al:filas inf))
                                                    (length (al:filas izq)) (length (al:filas der)))))))
                tablah (* 6.0 (+ 6 (length libres)))
                tmp '(50 75 100 125 150 200 250 300 400 500 750 1000 2000))
          (while (and (cdr tmp)
                      (or (> (+ (/ (* w 1000.0) (car tmp)) margen) *al-ancho*)
                          (> (+ (/ (* h 1000.0) (car tmp)) margen)
                             (- *al-alto* tablah 32.0))))
            (setq tmp (cdr tmp)))
          (setq n (max 100 (car tmp)))
          (initget 6)
          (if (null (setq esc (getint (strcat "\nEscala 1: <" (itoa n) ">: "))))
            (setq esc n))
          (if (< esc (car tmp))
            (progn (princ (strcat "\nA 1:" (itoa esc) " no cabe en la hoja. Uso 1:" (itoa n) "."))
                   (setq esc n)))
          (setq k (/ esc 1000.0))                          ; metros por cada mm de papel

          ;; 7. Lugar de la hoja nueva
          (setvar "OSMODE" 0)
          (setq q (getpoint "\nToca un lugar vacio para el plano nuevo <Enter = a la derecha de todo>: "))
          (if q
            (setq q (trans q 1 0) sx (car q) sy (cadr q))
            (setq sx (+ (car (getvar "EXTMAX")) (* 20.0 k)) sy y1))

          (al:capa "AL_LINDERO"    7 nil)                  ; blanco: se imprime negro
          (al:capa "AL_CONSTRUIDO" 8 11053224)             ; gris
          (al:capa "AL_LIBRE"      3 12116912)             ; verde claro
          (al:capa "AL_LIBRE_ROJO" 1 16711680)             ; rojo, tambien al imprimir
          (al:capa "AL_COTAS"      7 nil)
          (al:capa "AL_TEXTOS"     7 nil)
          (al:capa "AL_MARCO"      7 nil)
          (al:estilos)

          ;; 8. Dibujar las dos hojas, una al lado de la otra
          (setq sx2 (+ sx (* k (+ *al-ancho* 20.0))))
          (al:hoja sx  nil terr libres sup inf izq der x1 y1 x2 y2)
          (al:hoja sx2 T   terr libres sup inf izq der x1 y1 x2 y2)

          (vla-ZoomWindow (vlax-get-acad-object)
            (vlax-3d-point (list sx sy 0.0))
            (vlax-3d-point (list (+ sx2 (* k *al-ancho*)) (+ sy (* k *al-alto*)) 0.0)))

          (princ (strcat "\nTerreno " (rtos aterr 2 2) " = construida " (rtos acon 2 2)
                         " + libre " (rtos alib 2 2) " m2"))

          ;; 9. Los dos PDF
          (if (setq ruta (getfiled "Guardar el PDF (la copia AL se guarda al lado)"
                           (strcat (getvar "DWGPREFIX")
                                   (vl-filename-base (getvar "DWGNAME")) "_AREAS")
                           "pdf" 1))
            (progn
              (al:guardar sx ruta)
              (al:guardar sx2 (strcat (substr ruta 1 (- (strlen ruta) 4)) "_COPIA.pdf")))
            (princ "\nPlanos dibujados, sin PDF."))))))
  (*error* nil))

(princ "\nListo. Escribe AREASVERSION5 para usarlo.")
(princ)
