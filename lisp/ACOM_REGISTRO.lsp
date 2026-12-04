;;; ============================================================
;;; ACOM_REGISTRO.LSP
;;; Version : 3.0
;;; Fecha   : 07-nov-2026
;;; Comando : ACOM_REGISTRO
;;; Descripcion:
;;;   Traza acometidas desde un REGISTRO hacia los lotes SIGUIENDO
;;;   LA RUTA DE LA LINEA DEL DUCTO:
;;;     registro -> por el ducto hasta quedar frente al lote ->
;;;     frente del lote -> punta (max. 2 m dentro) con flecha en
;;;     bloque PUNTA_ACOM.
;;;   El ducto da la direccion (calle recta, inclinada o curva),
;;;   el lado (izq/der) y el orden de numeracion.
;;;     Modo LOTES : polilineas cerradas de los lotes (filtro por
;;;                  capa de un lote de muestra, sin duplicados).
;;;     Modo TRAMO : clic en inicio, cada lindero y fin del frente.
;;;   Patron RUTA (sigue el ducto) o ABANICO (linea directa).
;;;   Un solo U deshace cada ejecucion.
;;; v3.0: acometidas siguen la linea del ducto; orden y lado por
;;;       ducto; longitud real por acometida y total para metrado.
;;; ============================================================

;;; ------------------- PARAMETROS CONFIGURABLES ----------------
(setq *AR_PATRON*    "RUTA")            ; "RUTA" = sigue ducto | "ABANICO" = directa
(setq *AR_BLOQUE*    "PUNTA_ACOM")      ; bloque de la flecha
(setq *AR_CAPA*      "ELEC_ACOMETIDAS") ; capa de acometidas y flechas
(setq *AR_CAPA_COL*  4)                 ; color de la capa
(setq *AR_CAPA_NUM*  "ELEC_ACOM_NUM")   ; capa de numeracion
(setq *AR_NUM_COL*   2)                 ; color capa numeracion
(setq *AR_PROF_MAX*  2.0)               ; penetracion maxima en lote (m)
(if (not *AR_PROF*) (setq *AR_PROF* 2.0)) ; penetracion por defecto (m)
(setq *AR_DIST_MAX*  50.0)              ; longitud max de acometida (m)
(setq *AR_TOL_DUP*   1.0)               ; frentes a menos de esto = mismo lote (m)
(setq *AR_PASOS_ARC* 8)                 ; subdivisiones por arco del ducto
(setq *AR_NUMERAR*   T)                 ; T = numerar, nil = no
(setq *AR_PREFIJO*   "")                ; prefijo del numero, ej. "A-"
(setq *AR_TXT_ALT*   1.00)              ; altura de texto del numero (m)
(setq *AR_DEC*       2)                 ; decimales en reportes
(if (not *AR_CONT*) (setq *AR_CONT* 1)) ; contador (sigue entre ejecuciones)
;;; -------------------------------------------------------------

(vl-load-com)

;;; ---------- Utilidades vectoriales (2D) ----------
(defun AR:2d   (p) (list (car p) (cadr p)))
(defun AR:3d   (p) (list (car p) (cadr p) 0.0))
(defun AR:sub  (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b))))
(defun AR:add  (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b))))
(defun AR:scl  (v s) (list (* (car v) s) (* (cadr v) s)))
(defun AR:dot  (a b) (+ (* (car a) (car b)) (* (cadr a) (cadr b))))
(defun AR:unit (v / l)
  (setq l (sqrt (AR:dot v v)))
  (if (> l 1e-9) (AR:scl v (/ 1.0 l)) (list 1.0 0.0))
)
(defun AR:largo (pts / l)
  (setq l 0.0)
  (while (cadr pts)
    (setq l (+ l (distance (car pts) (cadr pts))) pts (cdr pts))
  )
  l
)
(defun AR:limpia (pts / out)
  ;; quita puntos consecutivos repetidos
  (foreach p pts
    (if (or (not out) (> (distance p (car out)) 0.005))
      (setq out (cons p out))
    )
  )
  (reverse out)
)

;;; ---------- Capas y bloque ----------
(defun AR:capa (nom col)
  (if (not (tblsearch "LAYER" nom))
    (entmake (list '(0 . "LAYER")
                   '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 nom) '(70 . 0) (cons 62 col)
                   '(6 . "Continuous")))
  )
)

(defun AR:bloque ()
  (if (not (tblsearch "BLOCK" *AR_BLOQUE*))
    (progn
      (entmake (list '(0 . "BLOCK") (cons 2 *AR_BLOQUE*) '(70 . 0) '(10 0.0 0.0 0.0)))
      (entmake '((0 . "SOLID") (8 . "0") (62 . 0)
                 (10 0.0 0.0 0.0) (11 -0.35 0.12 0.0)
                 (12 -0.35 -0.12 0.0) (13 -0.35 -0.12 0.0)))
      (entmake '((0 . "ENDBLK")))
    )
  )
)

;;; ---------- Ducto ----------
(defun AR:pide-ducto ( / e t0)
  (while
    (progn
      (setq e (car (entsel "\nSelecciona la LINEA DEL DUCTO (polilinea o linea): ")))
      (cond
        ((not e) (princ "\nNo se selecciono nada.") T)
        ((not (member (setq t0 (cdr (assoc 0 (entget e)))) '("LWPOLYLINE" "LINE")))
         (princ (strcat "\nEs " t0 ", se requiere LWPOLYLINE o LINE.")) T)
        (T nil)
      )
    )
  )
  e
)

(defun AR:bulges (duct)
  (if (= (cdr (assoc 0 (entget duct))) "LWPOLYLINE")
    (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 42)) (entget duct)))
  )
)

(defun AR:param (duct p / q)
  ;; parametro del punto del ducto mas cercano a p
  (setq q (vlax-curve-getClosestPointTo duct (AR:3d p)))
  (vlax-curve-getParamAtPoint duct q)
)

(defun AR:params (duct a b bul / lo hi out s bg k ps)
  ;; parametros intermedios entre a y b (vertices y arcos subdivididos)
  (setq lo (min a b) hi (max a b) out (list lo))
  (if (= (cdr (assoc 0 (entget duct))) "LWPOLYLINE")
    (progn
      (setq s (fix lo))
      (while (< s hi)
        (setq bg (nth s bul))
        (if (and bg (> (abs bg) 1e-9))
          (progn
            (setq k 1)
            (repeat *AR_PASOS_ARC*
              (setq ps (+ s (/ (float k) *AR_PASOS_ARC*)))
              (if (and (> ps lo) (< ps hi)) (setq out (cons ps out)))
              (setq k (1+ k))
            )
          )
          (if (and (> (1+ s) lo) (< (1+ s) hi)) (setq out (cons (1+ s) out)))
        )
        (setq s (1+ s))
      )
    )
  )
  (setq out (reverse (cons hi out)))
  (if (> a b) (reverse out) out)
)

;;; ---------- Frentes ----------
(defun AR:verts (e)
  (mapcar 'cdr (vl-remove-if-not '(lambda (x) (= (car x) 10)) (entget e)))
)

(defun AR:frente-ducto (e duct / vs n i a b m d bd best cen mid dir nrm)
  ;; frente = lado del lote cuyo punto medio queda mas cerca del ducto
  (setq vs (AR:verts e))
  (if (and (> (length vs) 1) (equal (car vs) (last vs) 1e-6))
    (setq vs (reverse (cdr (reverse vs))))
  )
  (setq n (length vs))
  (if (>= n 3)
    (progn
      (setq cen (AR:scl (apply 'mapcar (cons '+ vs)) (/ 1.0 n)))
      (setq bd 1e99 i 0 best nil)
      (repeat n
        (setq a (nth i vs) b (nth (rem (1+ i) n) vs))
        (if (> (distance a b) 0.01)
          (progn
            (setq m (AR:scl (AR:add a b) 0.5))
            (setq d (distance m (AR:2d (vlax-curve-getClosestPointTo duct (AR:3d m)))))
            (if (< d bd) (setq bd d best (list a b)))
          )
        )
        (setq i (1+ i))
      )
      (if best
        (progn
          (setq a   (car best) b (cadr best)
                mid (AR:scl (AR:add a b) 0.5)
                dir (AR:unit (AR:sub b a))
                nrm (list (- (cadr dir)) (car dir)))
          (if (< (AR:dot nrm (AR:sub cen mid)) 0.0)
            (setq nrm (AR:scl nrm -1.0))
          )
          (list mid nrm)
        )
      )
    )
  )
)

(defun AR:tramo (pts lado / out a b mid dir nrm)
  (while (cadr pts)
    (setq a (car pts) b (cadr pts)
          mid (AR:scl (AR:add a b) 0.5)
          dir (AR:unit (AR:sub b a))
          nrm (list (- (cadr dir)) (car dir)))
    (if (< (AR:dot nrm (AR:sub lado a)) 0.0)
      (setq nrm (AR:scl nrm -1.0))
    )
    (setq out (cons (list mid nrm) out)
          pts (cdr pts))
  )
  (reverse out)
)

(defun AR:dup-p (f datos / r)
  (foreach d datos
    (if (< (distance (car f) (car d)) *AR_TOL_DUP*) (setq r T))
  )
  r
)

;;; ---------- Geometria de una acometida ----------
(defun AR:geom (duct bul preg pr mid nrm / pq punta pts)
  ;; devuelve (lista_puntos punta pq) segun patron
  (setq punta (AR:add mid (AR:scl nrm *AR_PROF*)))
  (setq pq (AR:param duct mid))
  (if (and pq pr)
    (progn
      (if (= (strcase *AR_PATRON*) "ABANICO")
        (setq pts (list preg punta))
        (setq pts (append (list preg)
                          (mapcar '(lambda (p) (AR:2d (vlax-curve-getPointAtParam duct p)))
                                  (AR:params duct pr pq bul))
                          (list mid punta)))
      )
      (list (AR:limpia pts) punta pq)
    )
  )
)

(defun AR:lado (duct pq mid / q tg z)
  ;; "I" si el lote queda a la izquierda del sentido del ducto, "D" si a la derecha
  (setq q  (AR:2d (vlax-curve-getPointAtParam duct pq))
        tg (vlax-curve-getFirstDeriv duct pq)
        z  (- (* (car tg) (- (cadr mid) (cadr q)))
              (* (cadr tg) (- (car mid) (car q)))))
  (if (>= z 0.0) "I" "D")
)

;;; ---------- Dibujo ----------
(defun AR:dibuja (pts punta nrm / ant ptx)
  (setq ant (nth (- (length pts) 2) pts))
  (entmake
    (append
      (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 *AR_CAPA*)
            '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 0))
      (mapcar '(lambda (p) (cons 10 p)) pts)
    )
  )
  (entmake (list '(0 . "INSERT") (cons 2 *AR_BLOQUE*) (cons 8 *AR_CAPA*)
                 (cons 10 (AR:3d punta))
                 '(41 . 1.0) '(42 . 1.0) '(43 . 1.0)
                 (cons 50 (angle (AR:3d ant) (AR:3d punta)))))
  (if *AR_NUMERAR*
    (progn
      (setq ptx (AR:3d (AR:add punta (AR:scl nrm (* 1.5 *AR_TXT_ALT*)))))
      (entmake (list '(0 . "TEXT") (cons 8 *AR_CAPA_NUM*)
                     (cons 7 (getvar "TEXTSTYLE"))
                     (cons 10 ptx) (cons 11 ptx)
                     (cons 40 *AR_TXT_ALT*)
                     (cons 1 (strcat *AR_PREFIJO* (itoa *AR_CONT*)))
                     '(50 . 0.0) '(72 . 1) '(73 . 2)))
      (setq *AR_CONT* (1+ *AR_CONT*))
    )
  )
)

;;; ================== COMANDO PRINCIPAL ==================
(defun c:ACOM_REGISTRO ( / *error* old_cmd old_os modo x duct bul p_reg pr
                           ss i e f g datos geos pts p lado capa_lote filtro
                           n_reg n_tot n_lej n_dup n_izq n_der l_reg l_tot len)

  (defun *error* (msg)
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*")))
      (princ (strcat "\nError: " msg))
    )
    (command-s "._UNDO" "_END")
    (if old_cmd (setvar "CMDECHO" old_cmd))
    (if old_os  (setvar "OSMODE" old_os))
    (princ)
  )

  (setq old_cmd (getvar "CMDECHO")
        old_os  (getvar "OSMODE"))
  (setvar "CMDECHO" 0)
  (command "._UNDO" "_BEGIN")

  (AR:capa *AR_CAPA* *AR_CAPA_COL*)
  (AR:capa *AR_CAPA_NUM* *AR_NUM_COL*)
  (AR:bloque)

  ;; --- Datos generales ---
  (setq duct (AR:pide-ducto) bul (AR:bulges duct))

  (initget "Lotes Tramo")
  (setq modo (getkword "\nModo de frente [Lotes (polilineas)/Tramo (clics)] <Lotes>: "))
  (if (not modo) (setq modo "Lotes"))

  (if (= modo "Lotes")
    (progn
      (setq filtro '((0 . "LWPOLYLINE")))
      (if (setq e (car (entsel "\nSelecciona un LOTE de muestra (toma su capa) <Enter = todas>: ")))
        (progn
          (setq capa_lote (cdr (assoc 8 (entget e))))
          (setq filtro (list '(0 . "LWPOLYLINE") (cons 8 capa_lote)))
          (princ (strcat "\nSolo polilineas de la capa: " capa_lote))
        )
      )
    )
  )

  (initget 6)
  (setq x (getdist (strcat "\nPenetracion en el lote (m) <"
                           (rtos *AR_PROF* 2 2) ">, maximo "
                           (rtos *AR_PROF_MAX* 2 2) ": ")))
  (if x (setq *AR_PROF* x))
  (setq *AR_PROF* (min *AR_PROF* *AR_PROF_MAX*))

  (if *AR_NUMERAR*
    (progn
      (initget 6)
      (setq x (getint (strcat "\nNumero inicial <" (itoa *AR_CONT*) ">: ")))
      (if x (setq *AR_CONT* x))
    )
  )

  (setq n_tot 0 l_tot 0.0)

  ;; --- Bucle de registros ---
  (while
    (progn
      (initget "Ducto")
      (setq p_reg (getpoint "\n\n[CLICK] REGISTRO [Ducto = cambiar ducto] <Enter salir>: "))
    )
    (if (= p_reg "Ducto")
      (setq duct (AR:pide-ducto) bul (AR:bulges duct))
      (progn
        (setq p_reg (AR:2d (trans p_reg 1 0))
              pr    (AR:param duct p_reg)
              datos nil geos nil
              n_lej 0 n_dup 0 n_izq 0 n_der 0 n_reg 0 l_reg 0.0)

        ;; ---- Frentes ----
        (if (= modo "Lotes")
          (progn
            (princ "\nSelecciona los lotes que alimenta este registro: ")
            (if (setq ss (ssget filtro))
              (progn
                (setq i 0)
                (repeat (sslength ss)
                  (setq e (ssname ss i))
                  (if (setq f (AR:frente-ducto e duct))
                    (if (AR:dup-p f datos)
                      (setq n_dup (1+ n_dup))
                      (setq datos (cons f datos))
                    )
                  )
                  (setq i (1+ i))
                )
              )
            )
          )
          (progn
            (setq pts nil)
            (if (setq p (getpoint (trans (AR:3d p_reg) 0 1) "\nInicio del frente (primer lindero): "))
              (progn
                (setq pts (list (AR:2d (trans p 1 0))))
                (while (setq p (getpoint (trans (AR:3d (last pts)) 0 1)
                                         "\nSiguiente lindero / fin del frente [Enter para terminar]: "))
                  (setq pts (append pts (list (AR:2d (trans p 1 0)))))
                )
                (if (>= (length pts) 2)
                  (if (setq lado (getpoint "\nClic DENTRO de los lotes (indica el lado): "))
                    (setq datos (AR:tramo pts (AR:2d (trans lado 1 0))))
                  )
                  (princ "\nSe necesitan al menos 2 puntos (inicio y fin).")
                )
              )
            )
          )
        )

        ;; ---- Geometria siguiendo el ducto ----
        (foreach d datos
          (if (setq g (AR:geom duct bul p_reg pr (car d) (cadr d)))
            (if (> (AR:largo (car g)) *AR_DIST_MAX*)
              (setq n_lej (1+ n_lej))
              ;; (pts punta pq nrm mid)
              (setq geos (cons (list (car g) (cadr g) (caddr g) (cadr d) (car d)) geos))
            )
          )
        )
        ;; orden por posicion sobre el ducto
        (setq geos (vl-sort geos '(lambda (a b) (< (caddr a) (caddr b)))))

        ;; ---- Dibujo ----
        (foreach g geos
          (AR:dibuja (car g) (cadr g) (cadddr g))
          (setq len   (AR:largo (car g))
                l_reg (+ l_reg len)
                n_reg (1+ n_reg))
          (if (= (AR:lado duct (caddr g) (nth 4 g)) "I")
            (setq n_izq (1+ n_izq))
            (setq n_der (1+ n_der))
          )
        )
        (setq n_tot (+ n_tot n_reg) l_tot (+ l_tot l_reg))
        (princ (strcat "\n>>> Registro: " (itoa n_reg) " acometidas ("
                       (itoa n_izq) " izq / " (itoa n_der) " der) | "
                       (rtos l_reg 2 *AR_DEC*) " m"
                       (if (> n_dup 0) (strcat " | duplicadas omitidas: " (itoa n_dup)) "")
                       (if (> n_lej 0) (strcat " | mas de " (rtos *AR_DIST_MAX* 2 1)
                                               " m omitidas: " (itoa n_lej)) "")))
      )
    )
  )

  (command "._UNDO" "_END")
  (setvar "CMDECHO" old_cmd)
  (setvar "OSMODE" old_os)
  (princ (strcat "\nACOM_REGISTRO finalizado. Acometidas: " (itoa n_tot)
                 " | Longitud total: " (rtos l_tot 2 *AR_DEC*) " m"
                 (if *AR_NUMERAR* (strcat " | Siguiente numero: " (itoa *AR_CONT*)) "")))
  (princ)
)

(princ "\nACOM_REGISTRO v3.0 cargado. Escribe ACOM_REGISTRO para iniciar.")
(princ)