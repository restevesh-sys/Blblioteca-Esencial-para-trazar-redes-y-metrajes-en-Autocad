;;; UNIGAP.lsp  v5
;;; Filosofía nueva: NO tocar la geometría salvo que se pida explícitamente.
;;;   - Por defecto NO une tramos (respeta lo dibujado)
;;;   - Un bloque por NUDO (imposible duplicar)
;;;   - Etiqueta de longitud por tramo
;;; Incluye comando UNIGAPDIAG para calibrar distancias antes de ejecutar.

(vl-load-com)

;; ============================================================
;;  UTILIDADES
;; ============================================================

(defun uv:difang (a b / d)
  (setq d (abs (- a b)))
  (while (>= d (* 2 pi)) (setq d (- d (* 2 pi))))
  (if (> d pi) (setq d (- (* 2 pi) d)))
  d
)

;; Eje promedio ignorando sentido (ángulo duplicado).
;; 0° y 180° producen el mismo eje → orientación estable del bloque.
(defun uv:ejemedio (angs / vx vy)
  (setq vx 0.0 vy 0.0)
  (foreach a angs
    (setq vx (+ vx (cos (* 2.0 a)))
          vy (+ vy (sin (* 2.0 a)))))
  (if (< (+ (abs vx) (abs vy)) 1e-9)
    (car angs)
    (* 0.5 (atan vy vx)))
)

(defun uv:centro (pts / sx sy n)
  (setq sx 0.0 sy 0.0 n (length pts))
  (foreach p pts (setq sx (+ sx (car p)) sy (+ sy (cadr p))))
  (list (/ sx n) (/ sy n) 0.0)
)

;; ============================================================
;;  PUNTOS DE UNA ENTIDAD
;; ============================================================

(defun uv:pts (e / ed tp r en ed2 L n i)
  (setq ed (entget e) tp (cdr (assoc 0 ed)) r nil)
  (cond
    ((= tp "LINE")
     (setq r (list (cdr (assoc 10 ed)) (cdr (assoc 11 ed)))))
    ((= tp "LWPOLYLINE")
     (setq r (mapcar 'cdr (vl-remove-if-not
                            (function (lambda (x) (= (car x) 10))) ed))))
    ((= tp "POLYLINE")
     (setq en (entnext e))
     (while (and en (/= (cdr (assoc 0 (setq ed2 (entget en)))) "SEQEND"))
       (if (= (cdr (assoc 0 ed2)) "VERTEX")
         (setq r (append r (list (cdr (assoc 10 ed2))))))
       (setq en (entnext en))))
    (T
     (setq L (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e)) n 40 i 0)
     (repeat (1+ n)
       (setq r (append r (list (vlax-curve-getPointAtDist e (* L (/ (float i) n))))))
       (setq i (1+ i)))))
  (mapcar (function (lambda (p) (list (car p) (cadr p) 0.0))) r)
)

(defun uv:dedup (pts tol / r)
  (foreach p pts
    (if (or (null r) (> (distance p (car r)) tol)) (setq r (cons p r))))
  (reverse r)
)

;; ============================================================
;;  NUDOS: agrupa extremos cercanos.  Extremo = (id idx punto ang)
;; ============================================================

(defun uv:nudos (ends tol / rest nd queue cur m res)
  (setq rest ends res nil)
  (while rest
    (setq nd (list (car rest)) rest (cdr rest) queue nd)
    (while queue
      (setq cur (car queue) queue (cdr queue))
      (setq m (vl-remove-if-not
                (function (lambda (x) (<= (distance (caddr cur) (caddr x)) tol)))
                rest))
      (if m
        (progn
          (setq rest (vl-remove-if (function (lambda (x) (member x m))) rest))
          (setq nd (append nd m) queue (append queue m)))))
    (setq res (append res (list nd))))
  res
)

;; Construye la lista de extremos a partir de una lista de cadenas de puntos
(defun uv:extremos (chains / ends k ch)
  (setq ends nil k 0)
  (foreach ch chains
    (setq ends (append ends
        (list
          (list (* k 2) k (car ch)
                (angle (car ch) (cadr ch)))
          (list (1+ (* k 2)) k (last ch)
                (angle (last ch) (nth (- (length ch) 2) ch))))))
    (setq k (1+ k)))
  ends
)

;; ============================================================
;;  CADENAS (solo si el usuario pide UNIR)
;; ============================================================

(defun uv:mate (id mate) (cdr (assoc id mate)))

(defun uv:andar (items mate st usados / pts idx it pt sal ent)
  (setq pts nil ent st)
  (while (and ent (not (member (/ ent 2) usados)))
    (setq idx (/ ent 2) it (nth idx items) pt (cadr it))
    (if (= (rem ent 2) 1) (setq pt (reverse pt)))
    (setq pts    (append pts pt)
          usados (cons idx usados)
          sal    (if (= (rem ent 2) 0) (1+ (* 2 idx)) (* 2 idx))
          ent    (uv:mate sal mate)))
  (list pts usados)
)

(defun uv:cadenas (items mate / n usados res i st r)
  (setq n (length items) usados nil res nil i 0)
  (repeat n
    (if (not (member i usados))
      (progn
        (setq st (cond
                   ((null (uv:mate (* 2 i) mate))      (* 2 i))
                   ((null (uv:mate (1+ (* 2 i)) mate)) (1+ (* 2 i)))
                   (T nil)))
        (if st
          (progn (setq r (uv:andar items mate st usados))
                 (setq res (cons (car r) res) usados (cadr r))))))
    (setq i (1+ i)))
  (setq i 0)
  (repeat n
    (if (not (member i usados))
      (progn (setq r (uv:andar items mate (* 2 i) usados))
             (setq res (cons (car r) res) usados (cadr r))))
    (setq i (1+ i)))
  (reverse res)
)

;; ============================================================
;;  ETIQUETA
;; ============================================================

(defun uv:largo (ent)
  (vlax-curve-getDistAtParam ent (vlax-curve-getEndParam ent))
)

(defun uv:etiqueta (ent lay h / L pt prm der ang pt2)
  (setq L   (uv:largo ent)
        pt  (vlax-curve-getPointAtDist ent (/ L 2.0))
        prm (vlax-curve-getParamAtPoint ent pt)
        der (vlax-curve-getFirstDeriv ent prm)
        ang (angle '(0.0 0.0 0.0) der))
  (if (and (> ang (/ pi 2.0)) (< ang (* 1.5 pi))) (setq ang (+ ang pi)))
  (setq pt2 (polar pt (+ ang (/ pi 2.0)) (* h 0.3)))
  (entmake (list '(0 . "TEXT") (cons 8 lay)
                 (cons 10 pt2) (cons 11 pt2)
                 (cons 40 h) (cons 1 (strcat (rtos L 2 0) " m"))
                 (cons 50 ang) '(72 . 1) '(73 . 1)))
  L
)

;; ============================================================
;;  COMANDO DE DIAGNÓSTICO — ejecútalo PRIMERO
;;  Dibuja un círculo en cada nudo y escribe cuántos extremos tiene.
;;  Sirve para elegir el radio correcto sin modificar nada.
;; ============================================================

(defun c:UNIGAPDIAG ( / ss i e chains rad ends nudos nd c n1 n2 n3)
  (prompt "\n[DIAGNÓSTICO] Selecciona los tramos: ")
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,SPLINE"))))
  (if ss
    (progn
      (setq rad (getdist "\nRadio de nudo a probar <0.6>: "))
      (if (null rad) (setq rad 0.6))
      (command "_.UNDO" "_Begin")
      (setq chains nil i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (setq c (uv:dedup (uv:pts e) 1e-6))
        (if (>= (length c) 2) (setq chains (append chains (list c)))))
      (setq ends  (uv:extremos chains)
            nudos (uv:nudos ends rad)
            n1 0 n2 0 n3 0)
      (foreach nd nudos
        (setq c (uv:centro (mapcar 'caddr nd)))
        ;; círculo de diagnóstico en capa temporal
        (entmake (list '(0 . "CIRCLE") '(8 . "_DIAG_NUDOS")
                       (cons 10 c) (cons 40 rad)))
        (entmake (list '(0 . "TEXT") '(8 . "_DIAG_NUDOS")
                       (cons 10 c) (cons 11 c) (cons 40 (* rad 0.8))
                       (cons 1 (itoa (length nd))) '(72 . 1) '(73 . 1)))
        (cond ((= (length nd) 1) (setq n1 (1+ n1)))
              ((= (length nd) 2) (setq n2 (1+ n2)))
              (T                 (setq n3 (1+ n3)))))
      (command "_.UNDO" "_End")
      (prompt (strcat "\n--- DIAGNÓSTICO (radio " (rtos rad 2 2) ") ---"
                      "\n  Tramos leídos      : " (itoa (length chains))
                      "\n  Nudos totales      : " (itoa (length nudos))
                      "\n  Extremos libres (1): " (itoa n1)
                      "\n  Uniones simples (2): " (itoa n2)
                      "\n  Ramificaciones (3+): " (itoa n3)
                      "\n\nBorra la capa _DIAG_NUDOS cuando termines."))))
  (princ)
)

;; ============================================================
;;  COMANDO PRINCIPAL
;; ============================================================

(defun c:UNIGAP ( / ss i e items chains unir jt maxdev tol resp h
                    ref ed blk lyr sx sy sz gmax rot0
                    ends mate nd a b dif cad new polis lay res n L k ch)

  (command "_.UNDO" "_Begin")

  (prompt "\nSelecciona los tramos (sin los bloques): ")
  (setq ss (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,SPLINE"))))

  (if (null ss)
    (prompt "\nNo se seleccionó nada.")
    (progn

      ;; ---------- ¿unir o respetar lo dibujado? ----------
      (initget "Si No")
      (setq unir (getkword "\n¿UNIR tramos cercanos? [Si/No] <No>: "))
      (if (null unir) (setq unir "No"))

      (if (= unir "Si")
        (progn
          (setq jt (getdist "\nDistancia máxima para unir extremos <0.05>: "))
          (if (null jt) (setq jt 0.05))
          (setq maxdev (getreal "\nDesviación angular máx. en grados <30>: "))
          (if (null maxdev) (setq maxdev 30.0))
          (setq maxdev (* maxdev (/ pi 180.0))))
        (setq jt 0.0 maxdev 0.0))

      ;; ---------- simplificación ----------
      (setq tol (getreal "\nTolerancia de simplificación (0 = NO simplificar) <0>: "))
      (if (null tol) (setq tol 0.0))

      ;; ---------- texto ----------
      (initget "Si No")
      (setq resp (getkword "\n¿Colocar texto con longitud? [Si/No] <Si>: "))
      (if (null resp) (setq resp "Si"))
      (if (= resp "Si")
        (progn
          (setq h (getdist "\nAltura del texto <2.5>: "))
          (if (null h) (setq h 2.5))))

      ;; ---------- bloque ----------
      (setq ref (entsel "\nSelecciona el bloque a insertar <Enter=ninguno>: "))
      (if ref
        (progn
          (setq ed (entget (car ref)))
          (if (= (cdr (assoc 0 ed)) "INSERT")
            (progn
              (setq blk (cdr (assoc 2 ed))  lyr (cdr (assoc 8 ed))
                    sx  (cdr (assoc 41 ed)) sy  (cdr (assoc 42 ed))
                    sz  (cdr (assoc 43 ed)))
              (setq gmax (getdist "\nRadio de nudo (usa UNIGAPDIAG para calibrar) <0.6>: "))
              (if (null gmax) (setq gmax 0.6))
              (setq rot0 (getreal "\nGiro extra del bloque en grados <0>: "))
              (if (null rot0) (setq rot0 0.0))
              (setq rot0 (* rot0 (/ pi 180.0))))
            (progn (prompt "\nNo es un bloque; se ignora.") (setq ref nil)))))

      ;; ---------- leer items ----------
      ;; item = (ename  puntos  capa)
      (setq items nil i 0)
      (repeat (sslength ss)
        (setq e (ssname ss i) i (1+ i))
        (setq ch (uv:dedup (uv:pts e) 1e-6))
        (if (>= (length ch) 2)
          (setq items (append items
                        (list (list e ch (cdr (assoc 8 (entget e)))))))))

      ;; ---------- decidir uniones ----------
      (setq mate nil)
      (if (= unir "Si")
        (foreach nd (uv:nudos (uv:extremos (mapcar 'cadr items)) jt)
          (if (= (length nd) 2)                    ; SOLO grado 2
            (progn
              (setq a (car nd) b (cadr nd))
              (if (/= (cadr a) (cadr b))
                (progn
                  (setq dif (- pi (uv:difang (nth 3 a) (nth 3 b))))
                  (if (<= (abs dif) maxdev)
                    (setq mate (cons (cons (car a) (car b))
                                (cons (cons (car b) (car a)) mate))))))))))

      ;; ---------- generar tramos finales ----------
      (setq polis nil)
      (cond

        ;; CASO A: no unir y no simplificar → NO se toca la geometría
        ((and (= unir "No") (<= tol 0.0))
         (foreach it items
           (setq L (if (= resp "Si")
                     (uv:etiqueta (car it) (caddr it) h)
                     (uv:largo (car it))))
           (setq polis (append polis (list (list (cadr it) L))))))

        ;; CASO B: hay que reconstruir (unir y/o simplificar)
        (T
         (setq cad (uv:cadenas items mate) k 0)
         (foreach ch cad
           (setq ch (uv:dedup ch 1e-6))
           (if (> tol 0.0) (setq ch (uv:dp ch tol)))
           (if (>= (length ch) 2)
             (progn
               (setq lay (caddr (nth (min k (1- (length items))) items)))
               (setq new
                 (entmakex
                   (append
                     (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay)
                           '(100 . "AcDbPolyline") (cons 90 (length ch)) '(70 . 0))
                     (mapcar (function (lambda (p) (list 10 (car p) (cadr p)))) ch))))
               (if new
                 (progn
                   (setq L (if (= resp "Si") (uv:etiqueta new lay h) (uv:largo new)))
                   (setq polis (append polis (list (list ch L))))))))
           (setq k (1+ k)))
         ;; borrar originales SOLO si se reconstruyó
         (foreach it items (entdel (car it)))))

      ;; ---------- bloques: UNO POR NUDO ----------
      (if (and ref blk)
        (progn
          (setq ends (uv:extremos (mapcar 'car polis)) n 0)
          (foreach nd (uv:nudos ends gmax)
            (entmake (list '(0 . "INSERT") (cons 2 blk) (cons 8 lyr)
                           (cons 10 (uv:centro (mapcar 'caddr nd)))
                           (cons 41 sx) (cons 42 sy) (cons 43 sz)
                           (cons 50 (+ (uv:ejemedio
                                         (mapcar (function (lambda (x) (nth 3 x))) nd))
                                       rot0))))
            (setq n (1+ n)))
          (prompt (strcat "\nBloques insertados: " (itoa n) " (uno por nudo)"))))

      ;; ---------- informe ----------
      (prompt (strcat "\nTramos procesados: " (itoa (length polis))))
      (setq k 0)
      (foreach pl polis
        (setq k (1+ k))
        (prompt (strcat "\n  Tramo " (itoa k) ": " (rtos (cadr pl) 2 2) " m")))
    ))

  (command "_.UNDO" "_End")
  (princ)
)

;; Douglas-Peucker (solo se usa si tol > 0)
(defun uv:sub (l a b / r i)
  (setq i 0 r nil)
  (foreach p l (if (and (>= i a) (<= i b)) (setq r (cons p r))) (setq i (1+ i)))
  (reverse r)
)
(defun uv:dseg (p a b / dx dy l2 u)
  (setq dx (- (car b) (car a)) dy (- (cadr b) (cadr a))
        l2 (+ (* dx dx) (* dy dy)))
  (if (< l2 1e-12) (distance p a)
    (progn
      (setq u (max 0.0 (min 1.0 (/ (+ (* (- (car p) (car a)) dx)
                                      (* (- (cadr p) (cadr a)) dy)) l2))))
      (distance p (list (+ (car a) (* u dx)) (+ (cadr a) (* u dy)) 0.0))))
)
(defun uv:dp (pts tol / n a b dmax idx i d)
  (setq n (length pts))
  (if (or (< n 3) (<= tol 0.0)) pts
    (progn
      (setq a (car pts) b (last pts) dmax -1.0 idx 0 i 0)
      (foreach p pts
        (if (and (> i 0) (< i (1- n)))
          (progn (setq d (uv:dseg p a b)) (if (> d dmax) (setq dmax d idx i))))
        (setq i (1+ i)))
      (if (> dmax tol)
        (append (uv:dp (uv:sub pts 0 idx) tol) (cdr (uv:dp (uv:sub pts idx (1- n)) tol)))
        (list a b))))
)

(princ "\nUNIGAP v5 cargado.")
(princ "\n  UNIGAP     → procesar")
(princ "\n  UNIGAPDIAG → diagnosticar nudos (ejecútalo primero)")
(princ)
