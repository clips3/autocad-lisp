;;; ==========================================================================
;;; Automação AutoCAD LISP: Controle de Transparência de Layers do projeto
;;;
;;; Comandos:
;;;   - VPA60 ou VT : Define 60% de transparência nas layers configuradas abaixo
;;;                   e 80% especificamente na layer PP_CUBETA
;;;   - VPA0  ou VO : Retira a transparência dessas layers (define para 0%)
;;;
;;; Desenvolvido para: Proplan Engenharia
;;;
;;; Retorna a relação única de layers atendidas pelos dois comandos.
;;; Para acrescentar ou remover uma layer, altere somente esta lista.
;;; ========================================================================== 

(defun VPA:GetLayerList ()
  '("PP_ARQUITETURA"
    "PP_LAYOUT"
    "PP_PROJEÇÃO"
    "PP_FORRO"
    "PP_COBERTURA"
    "PP_GARAGEM"
    "PP_VEGETAÇÃO"
    "PP_TEXTO"
    "PP_TEXTO PILAR"
    "PP_TEXTO VIGA"
    "PP_CUBETA"
    "PP_VIGA"
    "PP_PILAR"
    "PILAR - HATCH"
  )
)

(defun VPA:ResetEntityByLayer (ent / obj res)
  (setq obj (vlax-ename->vla-object ent))
  (setq res (vl-catch-all-apply 'vla-put-EntityTransparency (list obj "ByLayer")))
  (if (not (vl-catch-all-error-p res)) 1 0)
)

(defun VPA:ResetObjectsTransparency (layerList csvLayers / doc layersObj targetLayersUpper lockedLayers layObj updatedCount ss i ent data sub subData blkDef blkFlags blkName err)
  (setq doc (vla-get-ActiveDocument (vlax-get-acad-object)))
  (setq layersObj (vla-get-Layers doc))
  (setq targetLayersUpper (mapcar 'strcase layerList))
  (setq lockedLayers nil)
  (setq updatedCount 0)

  (vla-StartUndoMark doc)

  ;; Desbloqueia temporariamente layers alvo que estejam trancadas
  (foreach lay layerList
    (setq layObj (vl-catch-all-apply 'vla-Item (list layersObj lay)))
    (if (and (not (vl-catch-all-error-p layObj))
             (= (vla-get-Lock layObj) :vlax-true)
        )
      (progn
        (vla-put-Lock layObj :vlax-false)
        (setq lockedLayers (cons layObj lockedLayers))
      )
    )
  )

  (setq err
    (vl-catch-all-apply
      (function
        (lambda ()
          ;; 1. Entidades no Model Space e Paper Spaces filtradas nativamente pelo ssget
          (if (setq ss (ssget "_X" (list (cons 8 csvLayers))))
            (progn
              (setq i 0)
              (repeat (sslength ss)
                (setq ent (ssname ss i))
                (setq data (entget ent))
                (if (assoc 440 data)
                  (setq updatedCount (+ updatedCount (VPA:ResetEntityByLayer ent)))
                )
                ;; Verifica atributos do bloco, se houver
                (if (and (= (cdr (assoc 0 data)) "INSERT")
                         (= (cdr (assoc 66 data)) 1)
                    )
                  (progn
                    (setq sub (entnext ent))
                    (while (and sub
                                (setq subData (entget sub))
                                (/= (cdr (assoc 0 subData)) "SEQEND")
                           )
                      (if (and (assoc 440 subData)
                               (member (strcase (cdr (assoc 8 subData))) targetLayersUpper)
                          )
                        (setq updatedCount (+ updatedCount (VPA:ResetEntityByLayer sub)))
                      )
                      (setq sub (entnext sub))
                    )
                  )
                )
                (setq i (1+ i))
              )
            )
          )

          ;; 2. Entidades dentro de definições de blocos (ignora XRefs e spaces já varridos)
          (setq blkDef (tblnext "BLOCK" T))
          (while blkDef
            (setq blkFlags (cdr (assoc 70 blkDef)))
            (setq blkName (strcase (cdr (assoc 2 blkDef))))
            (if (and (= (logand blkFlags 4) 0)
                     (not (wcmatch blkName "*MODEL_SPACE*,*PAPER_SPACE*"))
                )
              (progn
                (setq ent (cdr (assoc -2 blkDef)))
                (while ent
                  (setq data (entget ent))
                  (if (and (assoc 440 data)
                           (member (strcase (cdr (assoc 8 data))) targetLayersUpper)
                      )
                    (setq updatedCount (+ updatedCount (VPA:ResetEntityByLayer ent)))
                  )
                  (setq ent (entnext ent))
                )
              )
            )
            (setq blkDef (tblnext "BLOCK"))
          )
        )
      )
    )
  )

  ;; Rebloqueia as layers que estavam trancadas originalmente
  (foreach layObj lockedLayers
    (vl-catch-all-apply 'vla-put-Lock (list layObj :vlax-true))
  )

  (vla-EndUndoMark doc)

  (if (vl-catch-all-error-p err)
    (princ (strcat "\n[Aviso] Erro ao ajustar transparência dos objetos: " (vl-catch-all-error-message err)))
  )
  updatedCount
)

;;; --- COMANDO 1: APLICAR TRANSPARÊNCIA (VPA60 / VT) ---
(defun c:VPA60 ( / layerList csvLayers csvLayers60 oldEcho updatedCount )
  (vl-load-com)
  
  ;; Lista das layers alvo
  (setq layerList (VPA:GetLayerList))
  (setq csvLayers "")
  (setq csvLayers60 "")
  
  ;; Filtra apenas as layers que existem no desenho para evitar erros na linha de comando
  (foreach lay layerList
    (if (tblsearch "LAYER" lay)
      (progn
        (if (= csvLayers "")
          (setq csvLayers lay)
          (setq csvLayers (strcat csvLayers "," lay))
        )
        (if (/= (strcase lay) "PP_CUBETA")
          (if (= csvLayers60 "")
            (setq csvLayers60 lay)
            (setq csvLayers60 (strcat csvLayers60 "," lay))
          )
        )
      )
    )
  )
  
  ;; Se pelo menos uma das layers existir no desenho
  (if (/= csvLayers "")
    (progn
      ;; Salva e desativa CMDECHO para evitar poluição visual na linha de comando
      (setq oldEcho (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      
      ;; Aplica transparência de 60% às demais layers encontradas
      (if (/= csvLayers60 "")
        (command "_.-layer" "_tr" "60" csvLayers60 "")
      )

      ;; Aplica transparência de 80% especificamente à layer PP_CUBETA
      (if (tblsearch "LAYER" "PP_CUBETA")
        (command "_.-layer" "_tr" "80" "PP_CUBETA" "")
      )

      ;; Garante que os objetos dessas layers (inclusive dentro de blocos) estejam com transparência ByLayer
      (setq updatedCount (VPA:ResetObjectsTransparency layerList csvLayers))
      
      ;; Restaura a variável CMDECHO
      (setvar "CMDECHO" oldEcho)
      
      ;; Garante que a exibição de transparência do AutoCAD está ligada
      (if (= (getvar "TRANSPARENCYDISPLAY") 0)
        (progn
          (setvar "TRANSPARENCYDISPLAY" 1)
          (princ "\n[Info] Variável TRANSPARENCYDISPLAY ativada para exibir as transparências na tela.")
        )
      )
      
      ;; Regenera o desenho para atualizar a visualização na tela imediatamente
      (command "_.regen")
      
      (princ (strcat "\nSucesso: transparência aplicada às layers: " csvLayers
                     " (PP_CUBETA: 80%; demais: 60%"
                     (if (> updatedCount 0)
                       (strcat "; " (itoa updatedCount) " objeto(s) ajustado(s) para ByLayer")
                       ""
                     )
                     ")"))
    )
    (princ "\nNenhuma das layers configuradas foi encontrada neste desenho.")
  )
  (princ)
)

;; Atalho VT, V6, T6, V60 e T60 para aplicar a transparência configurada
(defun c:VT () (c:VPA60))
(defun c:V6 () (c:VPA60))
(defun c:T6 () (c:VPA60))
(defun c:V60 () (c:VPA60))
(defun c:T60 () (c:VPA60))


;;; --- COMANDO 2: RETIRAR TRANSPARÊNCIA (VPA0 / VO) ---
(defun c:VPA0 ( / layerList csvLayers oldEcho updatedCount )
  (vl-load-com)
  
  ;; Lista das layers alvo
  (setq layerList (VPA:GetLayerList))
  (setq csvLayers "")
  
  ;; Filtra apenas as layers que existem no desenho
  (foreach lay layerList
    (if (tblsearch "LAYER" lay)
      (if (= csvLayers "")
        (setq csvLayers lay)
        (setq csvLayers (strcat csvLayers "," lay))
      )
    )
  )
  
  ;; Se pelo menos uma das layers existir no desenho
  (if (/= csvLayers "")
    (progn
      ;; Salva e desativa CMDECHO
      (setq oldEcho (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      
      ;; Define transparência como 0% (totalmente opaco)
      (command "_.-layer" "_tr" "0" csvLayers "")

      ;; Garante que os objetos dessas layers (inclusive dentro de blocos) estejam com transparência ByLayer
      (setq updatedCount (VPA:ResetObjectsTransparency layerList csvLayers))
      
      ;; Restaura CMDECHO
      (setvar "CMDECHO" oldEcho)
      
      ;; Regenera o desenho
      (command "_.regen")
      
      (princ (strcat "\nSucesso: Transparência removida (0%) das layers: " csvLayers
                     (if (> updatedCount 0)
                       (strcat " (" (itoa updatedCount) " objeto(s) ajustado(s) para ByLayer)")
                       ""
                     )))
    )
    (princ "\nNenhuma das layers configuradas foi encontrada neste desenho.")
  )
  (princ)
)

;; Atalhos VO, V0, T0 para remover a transparência (0%)
(defun c:VO () (c:VPA0))
(defun c:V0 () (c:VPA0))
(defun c:T0 () (c:VPA0))


;;; --- MENSAGEM DE BOAS-VINDAS NO CARREGAMENTO ---
(princ "\n=======================================================")
(princ "\nRotina de Controle de Transparência carregada!")
(princ "\n  > Aplicar transparência: VT, V6, T6, V60 ou T60")
(princ "\n  > Retirar (0%): VO, V0 ou T0")
(princ "\n=======================================================")
(princ)
