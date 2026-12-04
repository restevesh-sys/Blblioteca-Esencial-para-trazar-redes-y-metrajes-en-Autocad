;;; =====================================================================
;;; Comando     : RADIAL_FLEX
;;; Archivo     : RADIAL_FLEX.lsp
;;; Version     : 2.0
;;; Fecha       : 2026-10-16
;;; Descripcion : Traza radiales (acometidas) desde PARADAS ubicadas sobre
;;;               una TRONCAL seleccionada hacia los lotes de una fachada.
;;;               - Troncal: LINE, ARC, LWPOLYLINE (con o sin arcos),
;;;                 POLYLINE, SPLINE, CIRCLE o ELLIPSE (se detecta sola).
;;;               - Pregunta ID de la troncal, numero de paradas y como
;;;                 ubicarlas (Equidistante / Extremos / Manual).
;;;               - Radiales en Recta, Arco o Spline, con flecha alineada
;;;                 a la tangente final de cada radial.
;;;               - Metraje real sobre la curva, por parada y total.
;;; Cambios v2.0 respecto a la version original:
;;;   - Origen = paradas sobre la troncal (antes un solo punto suelto).
;;;   - Dibujo con entmake / ActiveX, sin COMMAND: no depende de los
;;;     prompts de LINE/PLINE/SPLINE de cada version de AutoCAD.
;;;   - OSMODE ya no se apaga ni se fuerza a 16383 al final: se respetan
;;;     los osnaps del usuario para picar fachadas y paradas.
;;;   - Flechas y resumen en capas propias: la capa de radiales queda
;;;     limpia para conteo y metrado por capa.
;;;   - UNDO agrupado (un solo U deshace todo) y manejo de *error*.
;;; =====================================================================

(vl-load-com)

;;; ------------------------- CONFIGURACION -----------------------------
(setq *RF_CAPA_RAD*   "ELEC_RADIALES")     ; capa de radiales (solo radiales)
(setq *RF_COLOR_RAD*  4)                   ; color ACI capa radiales
(setq *RF_CAPA_FLE*   "ELEC_RADIALES_FLE") ; capa de flechas
(setq *RF_COLOR_FLE*  4)
(setq *RF_CAPA_PAR*   "ELEC_PARADAS")      ; capa de marcas y etiquetas de paradas
(setq *RF_COLOR_PAR*  1)
(setq *RF_CAPA_TXT*   "ELEC_RADIALES_TXT") ; capa del texto resumen
(setq *RF_COLOR_TXT*  7)
(setq *RF_ANCHO_LOTE* 7.0)    ; ancho de lote por defecto (m)
(setq *RF_SEP_DOBLE*  1.0)    ; con 2 radiales por lote: +/- desde el centro del lote (m)
(setq *RF_TAM_FLECHA* 0.35)   ; largo de las alas de la flecha (m)
(setq *RF_ANG_FLECHA* 0.82)   ; apertura del ala (fraccion de pi)
(setq *RF_CURVATURA*  0.15)   ; sagita de Arco/Spline como fraccion de la cuerda (0.10 a 0.25)
(setq *RF_RADIO_PAR*  0.5)    ; radio del circulo que marca cada parada (m)
(setq *RF_ALT_PAR*    0.8)    ; altura del texto de etiqueta de parada
(setq *RF_ALT_TXT*    1.0)    ; altura del texto del resumen
(setq *RF_INTERLIN*   1.6)    ; interlineado del resumen (multiplo de la altura)
(setq *RF_DEC*        2)      ; decimales del metraje
(setq *RF_TIPO_DEF*   "Recta"); tipo de radial por defecto: Recta / Arco / Spline
(setq *RF_ID_DEF*     "T1")   ; ID de troncal por defecto
;;; ---------------------------------------------------------------------


;;; ========================= FUNCIONES AUXILIARES =======================

;; Punto a 2D con Z = 0
(defun rf:2d (p) (list (car p) (cadr p) 0.0))

;; Punto del SCP actual a SCU, en 2D
(defun rf:ucs->wcs (p) (rf:2d (trans p 1 0)))

;; Vector unitario 3D
(defun rf:unit (v / d)
  (setq d (distance '(0.0 0.0 0.0) v))
  (if (> d 1e-9) (mapcar '(lambda (x) (/ x d)) v) '(1.0 0.0 0.0))
)

;; Espacio actual (modelo o papel) como objeto VLA
(defun rf:espacio (/ doc)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (if (= (getvar "CVPORT") 1)
    (vla-get-PaperSpace doc)
    (vla-get-ModelSpace doc)
  )
)

;; Crea la capa si no existe
(defun rf:capa (nom col)
  (if (not (tblsearch "LAYER" nom))
    (entmake (list '(0 . "LAYER")
                   '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord")
                   (cons 2 nom) '(70 . 0) (cons 62 col) '(6 . "Continuous")))
  )
)

;; Texto simple
(defun rf:texto (p txt alt capa)
  (entmake (list '(0 . "TEXT") (cons 8 capa) (cons 10 p)
                 (cons 40 alt) (cons 1 txt) '(50 . 0.0)))
)

;; Linea
(defun rf:linea (p1 p2 capa)
  (if (entmake (list '(0 . "LINE") (cons 8 capa) (cons 10 p1) (cons 11 p2)))
    (entlast)
  )
)

;; Polilinea ligera; blgs = lista de bulges (misma longitud que pts) o nil
(defun rf:pline (pts blgs capa)
  (if (null blgs) (setq blgs (mapcar '(lambda (x) 0.0) pts)))
  (if (entmake
        (append
          (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 capa)
                '(100 . "AcDbPolyline") (cons 90 (length pts)) '(70 . 0))
          (apply 'append
                 (mapcar '(lambda (p b)
                            (list (cons 10 (list (car p) (cadr p))) (cons 42 b)))
                         pts blgs))))
    (entlast)
  )
)

;; Spline por 3 puntos de ajuste (ActiveX AddSpline)
(defun rf:spline (p1 pm p2 capa / pts arr t1 t2 obj)
  (setq pts (append p1 pm p2)
        arr (vlax-safearray-fill
              (vlax-make-safearray vlax-vbDouble (cons 0 (1- (length pts))))
              pts)
        t1  (rf:unit (mapcar '- pm p1))
        t2  (rf:unit (mapcar '- p2 pm))
        obj (vla-AddSpline (rf:espacio) arr (vlax-3d-point t1) (vlax-3d-point t2)))
  (vla-put-Layer obj capa)
  (vlax-vla-object->ename obj)
)

;; Longitud real de una curva
(defun rf:largo (e)
  (vlax-curve-getDistAtParam e (vlax-curve-getEndParam e))
)

;; Punto a una distancia sobre la curva (con tope en los extremos)
(defun rf:pto-dist (e d / L)
  (setq L (rf:largo e))
  (cond
    ((<= d 0.0) (vlax-curve-getStartPoint e))
    ((>= d L)   (vlax-curve-getEndPoint e))
    (t          (vlax-curve-getPointAtDist e d))
  )
)

;; Nombre legible del tipo de troncal
(defun rf:tipo-ent (e / ed typ)
  (setq ed (entget e) typ (cdr (assoc 0 ed)))
  (cond
    ((= typ "LINE")   "Recta")
    ((= typ "ARC")    "Arco")
    ((= typ "SPLINE") "Spline")
    ((= typ "LWPOLYLINE")
     (if (vl-some '(lambda (x) (and (= (car x) 42) (/= (cdr x) 0.0))) ed)
       "Polilinea con arcos"
       "Polilinea recta"))
    ((= typ "POLYLINE") "Polilinea 2D/3D")
    ((= typ "CIRCLE")   "Circulo")
    ((= typ "ELLIPSE")  "Elipse")
    (t typ)
  )
)

;; Flecha en el extremo final de la radial, alineada a su tangente
(defun rf:flecha (e tam capa / pf d ang)
  (setq pf  (vlax-curve-getEndPoint e)
        d   (vlax-curve-getFirstDeriv e (vlax-curve-getEndParam e))
        ang (angle '(0.0 0.0) (list (car d) (cadr d))))
  (rf:pline (list (polar pf (+ ang (* pi *RF_ANG_FLECHA*)) tam)
                  pf
                  (polar pf (- ang (* pi *RF_ANG_FLECHA*)) tam))
            nil capa)
)

;; Dibuja una radial de po a pd. eje = vector parada -> centro de fachada,
;; sirve para curvar hacia afuera del abanico y evitar cruces.
(defun rf:radial (po pd eje tipo capa / cr side c ang s pm)
  (setq c (distance po pd))
  (if (> c 1e-6)
    (progn
      (setq cr   (- (* (car eje) (- (cadr pd) (cadr po)))
                    (* (cadr eje) (- (car pd) (car po))))
            side (if (< cr -1e-6) -1.0 1.0)   ; +1 = destino a la izquierda del eje
            ang  (angle po pd)
            s    (* *RF_CURVATURA* c))
      (cond
        ((= tipo "Arco")
         ;; bulge = 2*sagita/cuerda; signo negativo = combado a la izquierda
         (rf:pline (list po pd) (list (* -2.0 side *RF_CURVATURA*) 0.0) capa))
        ((= tipo "Spline")
         (setq pm (rf:2d (polar (polar po ang (/ c 2.0))
                                (+ ang (* side (/ pi 2.0))) s)))
         (rf:spline po pm pd capa))
        (t (rf:linea po pd capa))
      )
    )
  )
)


;;; ============================ COMANDO ================================

(defun c:RADIAL_FLEX (/ *error* doc old_ce sel ent tipo_tr largo_tr id_tr n_par
                        modo tipo_rad ancho k p lst_par p_par n_p cad p_f1 p_f2
                        ang_f cant_lotes serv p_c dests pd eje e n_rad met_par
                        tot_rad tot_met resumen p_txt lin fila s)

  (defun *error* (msg)
    (if old_ce (setvar "CMDECHO" old_ce))
    (if doc (vla-EndUndoMark doc))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*QUIT*,*EXIT*,*BREAK*")))
      (princ (strcat "\nError: " msg))
    )
    (princ)
  )

  (setq doc    (vla-get-ActiveDocument (vlax-get-acad-object))
        old_ce (getvar "CMDECHO"))
  (setvar "CMDECHO" 0)
  (vla-StartUndoMark doc)

  (rf:capa *RF_CAPA_RAD* *RF_COLOR_RAD*)
  (rf:capa *RF_CAPA_FLE* *RF_COLOR_FLE*)
  (rf:capa *RF_CAPA_PAR* *RF_COLOR_PAR*)
  (rf:capa *RF_CAPA_TXT* *RF_COLOR_TXT*)

  ;; ---- 1. Troncal ----
  (while (not ent)
    (setvar "ERRNO" 0)
    (setq sel (entsel "\n1. Selecciona la TRONCAL (linea, arco, polilinea o spline): "))
    (cond
      ((null sel)
       (if (/= (getvar "ERRNO") 7) (exit))           ; Enter/Esc = salir
       (princ "\nNo se selecciono nada, intenta de nuevo."))
      ((vl-catch-all-error-p
         (vl-catch-all-apply 'vlax-curve-getEndParam (list (car sel))))
       (princ "\nEsa entidad no es una curva valida para troncal."))
      (t (setq ent (car sel)))
    )
  )
  (setq tipo_tr  (rf:tipo-ent ent)
        largo_tr (rf:largo ent))
  (princ (strcat "\n   Troncal detectada: " tipo_tr
                 ", L = " (rtos largo_tr 2 *RF_DEC*) " m"))

  ;; ---- 2. ID de troncal ----
  (setq id_tr (getstring T (strcat "\n2. Nombre o ID de la troncal <" *RF_ID_DEF* ">: ")))
  (if (= id_tr "") (setq id_tr *RF_ID_DEF*))

  ;; ---- 3. Numero de paradas ----
  (initget 7)
  (setq n_par (getint "\n3. Cuantas PARADAS tendra la troncal?: "))

  ;; ---- 4. Ubicacion de paradas ----
  (initget "Equidistante Extremos Manual")
  (setq modo (getkword "\n4. Ubicacion de paradas [Equidistante/Extremos/Manual] <Equidistante>: "))
  (if (null modo) (setq modo "Equidistante"))
  (if (and (= modo "Extremos") (< n_par 2)) (setq modo "Equidistante"))

  (cond
    ;; Manual: el usuario pica cada parada, se proyecta sobre la troncal
    ((= modo "Manual")
     (setq k 1)
     (repeat n_par
       (setq p (getpoint (strcat "\n   Pica la parada " (itoa k) " sobre la troncal: ")))
       (if (null p) (exit))
       (setq lst_par (cons (vlax-curve-getClosestPointTo ent (trans p 1 0)) lst_par)
             k       (1+ k))
     )
     ;; numerar en el sentido de la troncal
     (setq lst_par (vl-sort lst_par
                            '(lambda (a b)
                               (< (vlax-curve-getDistAtPoint ent a)
                                  (vlax-curve-getDistAtPoint ent b))))))
    ;; Extremos: primera parada al inicio, ultima al final, resto repartido
    ((= modo "Extremos")
     (setq k 0)
     (repeat n_par
       (setq lst_par (cons (rf:pto-dist ent (* largo_tr (/ k (float (1- n_par))))) lst_par)
             k       (1+ k)))
     (setq lst_par (reverse lst_par)))
    ;; Equidistante: tramos iguales, sin paradas en los extremos
    (t
     (setq k 1)
     (repeat n_par
       (setq lst_par (cons (rf:pto-dist ent (* largo_tr (/ k (float (1+ n_par))))) lst_par)
             k       (1+ k)))
     (setq lst_par (reverse lst_par)))
  )

  ;; ---- 5. Tipo de radial ----
  (initget "Recta Arco Spline")
  (setq tipo_rad (getkword (strcat "\n5. Tipo de radial [Recta/Arco/Spline] <" *RF_TIPO_DEF* ">: ")))
  (if (null tipo_rad) (setq tipo_rad *RF_TIPO_DEF*))

  ;; ---- 6. Ancho de lote ----
  (initget 6)
  (setq ancho (getdist (strcat "\n6. Ancho de lote <" (rtos *RF_ANCHO_LOTE* 2 2) ">: ")))
  (if (null ancho) (setq ancho *RF_ANCHO_LOTE*))

  ;; ---- Marcar paradas ----
  (setq n_p 0)
  (foreach p_par lst_par
    (setq n_p (1+ n_p))
    (entmake (list '(0 . "CIRCLE") (cons 8 *RF_CAPA_PAR*)
                   (cons 10 (rf:2d p_par)) (cons 40 *RF_RADIO_PAR*)))
    (rf:texto (rf:2d (polar p_par (/ pi 4.0) (* 1.5 *RF_RADIO_PAR*)))
              (strcat id_tr "-P" (itoa n_p)) *RF_ALT_PAR* *RF_CAPA_PAR*)
  )

  ;; ---- 7. Radiales por parada ----
  (setq n_p 0 tot_rad 0 tot_met 0.0 resumen nil)
  (foreach p_par lst_par
    (setq n_p     (1+ n_p)
          cad     (vlax-curve-getDistAtPoint ent p_par)
          n_rad   0
          met_par 0.0)
    (princ (strcat "\n--- Parada " id_tr "-P" (itoa n_p)
                   " (a " (rtos cad 2 *RF_DEC*) " m del inicio de la troncal) ---"))
    (setq p_f1 (getpoint "\n   Inicio de FACHADA (esquina del primer lote) <Enter = omitir parada>: "))
    (if p_f1
      (progn
        (setq p_f2 (getpoint p_f1 "\n   Direccion de la FACHADA: "))
        (if (null p_f2) (exit))
        (setq p_f1  (rf:ucs->wcs p_f1)
              p_f2  (rf:ucs->wcs p_f2)
              ang_f (angle p_f1 p_f2))
        (initget 7)
        (setq cant_lotes (getint "\n   Cuantos lotes alimentar desde esta parada?: "))
        (setq serv nil)
        (while (not (member serv '(1 2)))
          (initget 6)
          (setq serv (getint "\n   Radiales por lote (1 o 2) <1>: "))
          (if (null serv) (setq serv 1))
          (if (not (member serv '(1 2))) (princ "\n   Solo 1 o 2."))
        )
        ;; eje del abanico: parada -> centro del frente de lotes
        (setq eje (mapcar '- (rf:2d (polar p_f1 ang_f (/ (* cant_lotes ancho) 2.0)))
                             (rf:2d p_par)))
        (setq k 0)
        (repeat cant_lotes
          (setq p_c (rf:2d (polar p_f1 ang_f (+ (* k ancho) (/ ancho 2.0)))))
          (setq dests (if (= serv 1)
                        (list p_c)
                        (list (rf:2d (polar p_c ang_f (- *RF_SEP_DOBLE*)))
                              (rf:2d (polar p_c ang_f *RF_SEP_DOBLE*)))))
          (foreach pd dests
            (setq e (rf:radial (rf:2d p_par) pd eje tipo_rad *RF_CAPA_RAD*))
            (if e
              (progn
                (setq met_par (+ met_par (rf:largo e))
                      n_rad   (1+ n_rad))
                (rf:flecha e *RF_TAM_FLECHA* *RF_CAPA_FLE*)
              )
            )
          )
          (setq k (1+ k))
        )
      )
    )
    (setq tot_rad (+ tot_rad n_rad)
          tot_met (+ tot_met met_par)
          resumen (cons (list (strcat id_tr "-P" (itoa n_p)) cad n_rad met_par) resumen))
  )
  (setq resumen (reverse resumen))

  ;; ---- 8. Resumen ----
  (setq lin (list (strcat "TRONCAL " id_tr " (" tipo_tr ") L= "
                          (rtos largo_tr 2 *RF_DEC*) " m - Radiales tipo " tipo_rad)))
  (foreach fila resumen
    (setq lin (cons (strcat (nth 0 fila) " (a " (rtos (nth 1 fila) 2 *RF_DEC*) " m): "
                            (itoa (nth 2 fila)) " radiales, "
                            (rtos (nth 3 fila) 2 *RF_DEC*) " m")
                    lin))
  )
  (setq lin (reverse (cons (strcat "TOTAL: " (itoa tot_rad) " radiales, "
                                   (rtos tot_met 2 *RF_DEC*) " m")
                           lin)))
  (foreach s lin (princ (strcat "\n" s)))

  (setq p_txt (getpoint "\nClic para ubicar el resumen <Enter = no insertar>: "))
  (if p_txt
    (progn
      (setq p_txt (rf:ucs->wcs p_txt) k 0)
      (foreach s lin
        (rf:texto (list (car p_txt)
                        (- (cadr p_txt) (* k *RF_ALT_TXT* *RF_INTERLIN*))
                        0.0)
                  s *RF_ALT_TXT* *RF_CAPA_TXT*)
        (setq k (1+ k))
      )
    )
  )

  (vla-EndUndoMark doc)
  (setvar "CMDECHO" old_ce)
  (princ)
)

(princ "\nRADIAL_FLEX v2.0 cargado. Escribe RADIAL_FLEX para ejecutar.")
(princ)
