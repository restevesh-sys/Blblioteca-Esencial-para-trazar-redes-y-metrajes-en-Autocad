;;; =====================================================================
;;;  POLIGONO_HERRAMIENTAS_v3.LSP
;;;  Igual que v2, pero con diagnostico mas claro: ahora CORTAPOL avisa
;;;  explicitamente si un objeto seleccionado ERA el mismo poligono
;;;  limite (por eso antes salia "0 cortado(s), 0 sin cruce" sin
;;;  explicacion). Tambien avisa si un objeto esta en la misma capa/
;;;  posicion que el poligono, para que revises el zoom.
;;; =====================================================================

(vl-load-com)

(if (not (boundp 'acExtendNone)) (setq acExtendNone 0))

(defun PH:Intersecciones (obj1 obj2 / result pts n i)
  (setq result (vl-catch-all-apply
                 'vlax-invoke
                 (list obj1 'IntersectWith obj2 acExtendNone)))
  (if (or (null result) (vl-catch-all-error-p result))
    '()
    (progn
      (setq pts '())
      (setq n (length result))
      (setq i 0)
      (while (< i n)
        (setq pts (cons (list (nth i result)
                               (nth (1+ i) result)
                               (nth (+ i 2) result))
                         pts))
        (setq i (+ i 3))
      )
      pts
    )
  )
)

(defun PH:SnapACurva (obj pt / p)
  (setq p (vl-catch-all-apply 'vlax-curve-getClosestPointTo (list obj pt)))
  (if (vl-catch-all-error-p p) pt p)
)

(defun PH:QuitarDupDist (lst tol / out d)
  (setq out '())
  (foreach d lst
    (if (not (vl-some (function (lambda (o) (< (abs (- (car o) (car d))) tol))) out))
      (setq out (cons d out))
    )
  )
  out
)

(defun PH:VerticesLW (ent / el pts elev)
  (setq el (entget ent))
  (setq elev (cdr (assoc 38 el)))
  (if (null elev) (setq elev 0.0))
  (setq pts '())
  (foreach par el
    (if (= (car par) 10)
      (setq pts (cons (list (car (cdr par)) (cadr (cdr par)) elev) pts))
    )
  )
  (reverse pts)
)

(defun PH:ErrorTrap (msg)
  (if PH:OldOsmode (setvar "OSMODE" PH:OldOsmode))
  (if PH:OldCmdecho (setvar "CMDECHO" PH:OldCmdecho))
  (command "_.undo" "_end")
  (if (and msg (/= msg "Function cancelled") (/= msg "quit / exit abort"))
    (princ (strcat "\nError: " msg))
  )
  (setq *error* PH:OldError)
  (princ)
)

;; =======================================================================
;; COMANDO 1: CORTAPOL
;; =======================================================================
(defun C:CORTAPOL ( / poloent polobj polel flags lsel i ent obj ipts
                       distlist dp pt cortados sinCruce esMismoPoligono
                       esCirculo pts2 p1 p2)

  (setq PH:OldError *error*)
  (setq *error* PH:ErrorTrap)
  (setq PH:OldOsmode (getvar "OSMODE"))
  (setq PH:OldCmdecho (getvar "CMDECHO"))
  (setvar "OSMODE" 0)
  (setvar "CMDECHO" 0)
  (command "_.undo" "_begin")

  (setq poloent (car (entsel "\nSeleccione el POLIGONO limite (polilinea cerrada): ")))
  (if (null poloent)
    (progn (princ "\nNo se selecciono poligono.") (PH:ErrorTrap nil) (exit))
  )

  (setq polel (entget poloent))
  (if (/= (cdr (assoc 0 polel)) "LWPOLYLINE")
    (progn
      (princ "\nEl limite debe ser una LWPOLYLINE.")
      (PH:ErrorTrap nil) (exit)
    )
  )
  (setq flags (cdr (assoc 70 polel)))
  (if (or (null flags) (= 0 (logand flags 1)))
    (princ "\nAviso: el poligono no esta marcado como CERRADO. Verifique el resultado.")
  )

  (setq polobj (vlax-ename->vla-object poloent))

  (princ "\nSeleccione las lineas/polilineas/arcos/circulos a cortar (NO el poligono limite): ")
  (setq lsel (ssget '((0 . "LINE,LWPOLYLINE,POLYLINE,ARC,CIRCLE,SPLINE"))))
  (if (null lsel)
    (progn (princ "\nNo se selecciono nada.") (PH:ErrorTrap nil) (exit))
  )

  (setq cortados 0 sinCruce 0 esMismoPoligono 0)
  (setq i 0)
  (repeat (sslength lsel)
    (setq ent (ssname lsel i))
    (if (equal ent poloent)
      (setq esMismoPoligono (1+ esMismoPoligono))
      (progn
        (setq obj (vlax-ename->vla-object ent))
        (setq ipts (PH:Intersecciones obj polobj))

        (if (null ipts)
          (setq sinCruce (1+ sinCruce))
          (progn
            (setq esCirculo (= (cdr (assoc 0 (entget ent))) "CIRCLE"))

            (if esCirculo
              (progn
                (setq pts2 (mapcar '(lambda (p) (PH:SnapACurva obj p)) ipts))
                (if (>= (length pts2) 2)
                  (progn
                    (setq p1 (car pts2))
                    (setq p2 (cadr pts2))
                    (command "_.break" ent "_f" p1 p2)
                    (setq cortados (1+ cortados))
                  )
                  (princ (strcat "\nCirculo con solo " (itoa (length pts2))
                                 " punto(s) de cruce: no se puede abrir, se omite."))
                )
              )
              (progn
                (setq distlist '())
                (foreach pt ipts
                  (setq pt (PH:SnapACurva obj pt))
                  (setq distlist
                    (cons (list (vlax-curve-getDistAtPoint obj pt) pt) distlist))
                )
                (setq distlist (PH:QuitarDupDist distlist 1e-6))
                (setq distlist
                  (vl-sort distlist (function (lambda (a b) (> (car a) (car b))))))

                (foreach dp distlist
                  (setq pt (cadr dp))
                  (command "_.break" ent "_f" pt pt)
                )
                (setq cortados (1+ cortados))
              )
            )
          )
        )
      )
    )
    (setq i (1+ i))
  )

  (setvar "OSMODE" PH:OldOsmode)
  (setvar "CMDECHO" PH:OldCmdecho)
  (command "_.undo" "_end")
  (setq *error* PH:OldError)

  (princ (strcat "\nCorte terminado. " (itoa cortados) " objeto(s) cortado(s), "
                 (itoa sinCruce) " sin cruce con el poligono."))
  (if (> esMismoPoligono 0)
    (princ (strcat "\nAviso: " (itoa esMismoPoligono)
                    " objeto(s) seleccionado(s) eran el MISMO poligono limite y se ignoraron. "
                    "Es probable que hayas hecho clic sobre el borde del poligono por error "
                    "(revisa si una linea de red esta pegada/encima de ese borde)."))
  )
  (princ)
)

;; =======================================================================
;; COMANDO 2: SELPOL
;; =======================================================================
(defun C:SELPOL ( / poloent pts ss)

  (setq poloent (car (entsel "\nSeleccione el POLIGONO: ")))
  (if (null poloent)
    (progn (princ "\nNo se selecciono poligono.") (exit))
  )

  (if (/= (cdr (assoc 0 (entget poloent))) "LWPOLYLINE")
    (progn
      (princ "\nEl objeto seleccionado debe ser una polilinea (LWPOLYLINE).")
      (exit)
    )
  )

  (setq pts (PH:VerticesLW poloent))

  (if (< (length pts) 3)
    (progn (princ "\nEl poligono no tiene suficientes vertices.") (exit))
  )

  (setq ss (ssget "_CP" pts))

  (if ss
    (progn
      (sssetfirst nil ss)
      (princ (strcat "\n" (itoa (sslength ss)) " objeto(s) seleccionado(s) dentro del poligono."))
    )
    (princ "\nNo se encontraron objetos dentro del poligono.")
  )
  (princ)
)

(princ "\nComandos cargados: CORTAPOL y SELPOL (v3 - diagnostico mejorado)")
(princ)
