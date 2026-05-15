
(defun c:SL (/ ent1 ent2 p1 p2 refpt refx midx
              p1_start p2_start total_ext final_x
              mid_v1 mid_v2 offset_dir lastpline
              a1 a2 target)

  (vl-load-com)
  (princ "\n進入連續連線模式 (v4.5) [按 Enter 或 ESC 結束]")

  (while t
    (setq ent1 nil ent2 nil)

    (while (not ent1)
      (setvar "ERRNO" 0)
      (setq ent1 (car (entsel "\n選擇起點圖塊 [Enter 結束]: ")))
      (if (= (getvar "ERRNO") 52) (exit))
      (if (and ent1 (/= (cdr (assoc 0 (entget ent1))) "INSERT"))
        (progn (princ "\n所選非圖塊。") (setq ent1 nil))
      )
    )

    (while (not ent2)
      (setvar "ERRNO" 0)
      (setq ent2 (car (entsel "\n選擇終點圖塊 [Enter 結束]: ")))
      (if (= (getvar "ERRNO") 52) (exit))
      (if (and ent2 (/= (cdr (assoc 0 (entget ent2))) "INSERT"))
        (progn (princ "\n所選非圖塊。") (setq ent2 nil))
      )
    )

    (if (and ent1 ent2)
      (progn
        (setq p1 (cdr (assoc 10 (entget ent1)))
              p2 (cdr (assoc 10 (entget ent2)))
              total_ext (* *SL_UNIT* *SL_MULT*)
        )

        (setq refpt (getpoint
                      (strcat
                        "\n點選側邊參考點，決定線段畫在左/右側: "
                      )
                    )
        )

        (if (not refpt)
          (progn
            (princ "\n已取消。")
          )
          (progn
            (setq refx (car refpt)
                  midx (/ (+ (car p1) (car p2)) 2.0)
            )

            (if (< refx midx)
              (setq offset_dir -1.0)
              (setq offset_dir 1.0)
            )

            (if (< offset_dir 0.0)
              (setq p1_start (list (- (car p1) *SL_OFS*) (cadr p1))
                    p2_start (list (- (car p2) *SL_OFS*) (cadr p2))
              )
              (setq p1_start (list (+ (car p1) *SL_OFS*) (cadr p1))
                    p2_start (list (+ (car p2) *SL_OFS*) (cadr p2))
              )
            )

            (setq final_x (+ (car p1_start) (* total_ext offset_dir))
                  mid_v1 (list final_x (cadr p1))
                  mid_v2 (list final_x (cadr p2))
            )

            (while (_SL_IsBlocked mid_v1 mid_v2)
              (setq final_x (+ final_x (* *SL_UNIT* offset_dir))
                    mid_v1 (list final_x (cadr p1))
                    mid_v2 (list final_x (cadr p2))
              )
              (princ (strcat "\r自動閃避中... X=" (rtos final_x 2 2)))
            )

            (setvar "CMDECHO" 0)
            (command "_.pline"
                     p1_start
                     (list final_x (cadr p1))
                     (list final_x (cadr p2))
                     p2_start
                     "")
            (setq lastpline (entlast))
            (setvar "CMDECHO" 1)

            (setq a1 (SL-GetAttrValue ent1 "m00")
                  a2 (SL-GetAttrValue ent2 "m00")
            )

            (setq target
              (cond
                ((and a1 (= (strcase (substr a1 1 1)) "V")) '( "0_video line" "Continuous"))
                ((and a1 (= (strcase (substr a1 1 1)) "C")) '( "0_control" "Continuous"))
                ((and a1 (= (strcase (substr a1 1 1)) "S")) '( "0_audio line" "phantom"))
                ((and a1 (= (strcase (substr a1 1 1)) "M")) '( "0_audio line" "dashed2"))
                ((and a1 (= (strcase (substr a1 1 1)) "A")) '( "0_audio line" "Continuous"))
                ((and a1 (= (strcase (substr a1 1 1)) "U")) '( "0_lan" "dashed2"))
                ((and a1 (= (strcase (substr a1 1 1)) "L")) '( "0_lan" "Continuous"))
                ((and a1 (= (strcase (substr a1 1 1)) "D")) '( "0_XTP" "Continuous"))
                ((and a1 (= (strcase (substr a1 1 1)) "B")) '( "AV-SIGNAL-RF"))
                (T nil)
              )
            )

            (if target
              (progn
                (SL-EnsureLayer (car target))
                (SL-SetEntityLayer lastpline (car target))
                (if (/= (cadr target) "Continuous")
                  (progn
                    (SL-LoadLType (cadr target))
                    (SL-SetEntityLType lastpline (cadr target))
                  )
                )
              )
            )

            (princ "\n>> 已完成一組，請繼續...")
          )
        )
      )
    )
  )
  (princ)
)