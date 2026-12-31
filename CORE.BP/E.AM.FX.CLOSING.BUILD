* Version n dd/mm/yy  GLOBUS Release No. 200508 29/07/05
*-----------------------------------------------------------------------------
* <Rating>2197</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.AM.FX.CLOSING.BUILD(OUT.ARRAY)
!-------------------------------------------------------------------!
!                                                                   !
!  Date of Written    : 27/08/2003                                  !
!  Author             : AM Team Chennai                             !
!  Release            : G14.1.0                                     !
!  Enquiry routine to display the Cloed Forex                       !
!                                                                   !
!  Modifications                                                    !
!  ~~~~~~~~~~~~~~
!  14 Jan 2003 : CI_10016605
!                Return DEAL.DATE from FX.contract
!  28/05/04 - EN_10002270
*             This routine has been changed as a part back value file optimisation enhancement
*             Apart from the file access changes ( SC.VEH.YYYYMM to AM.VEH.MM)
*             there are no changes to existing functionality
!-------------------------------------------------------------------!
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.FOREX
$INSERT I_F.FX.CLOSING.GROUP
$INSERT I_F.SC.VALUATION.EXTRACT
$INSERT I_F.AM.VEH

      GOSUB GET.SEL.PARAMS
      GOSUB OPENFILES
      RETURN

*---------------------------
GET.SEL.PARAMS:
*---------------------------
      SAM.LIST =''
      EXTRACT.DATE =''
      LOCATE 'EXTRACT.DATE' IN D.FIELDS<1> SETTING ELEMENT.FOUND
      THEN
         EXTRACT.DATE =D.RANGE.AND.VALUE<ELEMENT.FOUND>
      END ELSE
         EXTRACT.DATE =TODAY
      END

      LOCATE 'SAM.NO' IN D.FIELDS<1> SETTING ELEMENT.FOUND
      THEN
         SAM.ID=D.RANGE.AND.VALUE<ELEMENT.FOUND>
      END ELSE
         SAM.ID=''
      END

      CNT =0
      SCV.ID =""
      RETURN

*-------------------------------
OPENFILES:
*-------------------------------
      DUMMY(1) =""
      ETEXT =""
      FN.FX = "F.FOREX"
      FP.FX = ""
      FX.ERR = ""
      R.FX = ""

      FN.FXCG = "F.FX.CLOSING.GROUP"
      FP.FXCG = ""
      CG.ERR = ""
      R.FXCG = ""

      FN.FX.HIS = "F.FOREX$HIS"
      FP.FX.HIS = ""

      FN.FXCG.HIS = "F.FX.CLOSING.GROUP$HIS"
      FP.FXCG.HIS = ""

* Opening Forex Table
      CALL OPF(FN.FX,FP.FX)

* Opening Forex Closing Group Table
      CALL OPF(FN.FXCG,FP.FXCG)

* Opening Forex History table
      CALL OPF(FN.FX.HIS,FP.FX.HIS)

* Opening Forex History table
      CALL OPF(FN.FXCG.HIS,FP.FXCG.HIS)

* Opening SCvaluation file
      IF EXTRACT.DATE EQ TODAY THEN
         FN.VALUATION.FILE = 'F.SC.VALUATION.EXTRACT'
         FP.VALUATION.FILE = ''
         FN.CONCAT ='F.SC.VALUATION.EXTRACT.CONCAT'
         FP.CONCAT =''
         CALL OPF(FN.CONCAT,FP.CONCAT)
         CALL OPF(FN.VALUATION.FILE,FP.VALUATION.FILE)
         GOSUB MAINPROCESS
      END ELSE
* Opening Historical valuation File
         FN.VALUATION.FILE = 'F.AM.VEH'
         FP.VALUATION.FILE = ''
         FN.CONCAT = 'F.SC.VEH.PORT.DATE.CON'
         FP.CONCAT =''

         CALL OPF(FN.CONCAT,FP.CONCAT)
         CALL AM.OPEN.VEH(FN.VALUATION.FILE,EXTRACT.DATE,FP.VALUATION.FILE,"")
         GOSUB BACKVALUEPROCESS
      END

      RETURN
*----------------
MAINPROCESS:
*----------------
      CONCAT.ID = SAM.ID
      CALL F.READ(FN.CONCAT,CONCAT.ID,R.CONCAT,FP.CONCAT,CONCAT.ERR)
      IF NOT(CONCAT.ERR) THEN
         LOOP
            REMOVE SCV.ID FROM R.CONCAT SETTING FND.POS
         WHILE SCV.ID
            FX.CLOSE.ID =""
            IF INDEX(SCV.ID,"FX",1) > 0 THEN
               CALL F.READ(FN.VALUATION.FILE,SCV.ID,R.SCV,FP.VALUATION.FILE,SCV.ERR)
               IF NOT(SCV.ERR) THEN
                  APP.ID = FIELD(SCV.ID,".",2)
                  FX.CLOSE.ID =""
                  DEAL.DATE = ""         ; *CI_10016605
                  APP.ID = APP.ID[1,LEN(APP.ID)-1]
                  CALL F.READ(FN.FX,APP.ID,R.FX,FP.FX,FX.ERR)
                  IF NOT(FX.ERR) THEN
                     FX.CLOSE.ID = R.FX<FX.CLOSING.ID>
                     DEAL.DATE = R.FX<FX.DEAL.DATE>          ; *CI_10016605
                  END ELSE
                     R.FX.HIS = ""
                     Y.ERROR = ""
                     CALL EB.READ.HISTORY.REC(FP.FX.HIS,APP.ID,R.FX.HIS,Y.ERROR)
                     IF NOT(Y.ERROR) THEN
                        FX.CLOSE.ID = R.FX.HIS<FX.CLOSING.ID>
                        DEAL.DATE = R.FX<FX.DEAL.DATE>       ; *CI_10016605
                     END
                  END
                  IF DUMMY(1) THEN
                     DUMMY(1): = FM:SCV.ID:VM:FX.CLOSE.ID : VM : DEAL.DATE       ; *CI_10016605
                  END ELSE
                     DUMMY(1) = SCV.ID :VM:FX.CLOSE.ID : VM : DEAL.DATE          ; *CI_10016605
                  END
                  CNT +=1
                  IF OUT.ARRAY THEN
                     OUT.ARRAY :=FM:CNT
                  END ELSE
                     OUT.ARRAY =CNT
                  END
               END
            END
         REPEAT
      END
      RETURN
*----------------
BACKVALUEPROCESS:
*----------------
      FX.IDS.VAR = ""
      FX.IDS = ""
      FX.POS = ""
      FX.ID = ""
      APP.ID = ""
      FXCG.FXS = ""
      TEMP.ID = ""
      R.CONCAT = ""
      CONCAT.ERR = ""
      ID.POS = 0
      CG.IDS = ""
      OUT.ARRAY = 0
      DUMMY(1) = ""
      DEAL.DATE.VAR = ''                 ; *CI_10016605
      CONCAT.ID = SAM.ID :".":EXTRACT.DATE
      CALL F.READ(FN.CONCAT,CONCAT.ID,R.CONCAT,FP.CONCAT,CONCAT.ERR)

*--------------Reading Concat File
      IF NOT(CONCAT.ERR) THEN
         LOOP
            SCV.ID = ""
            REMOVE SCV.ID FROM R.CONCAT SETTING FND.POS
         WHILE SCV.ID:FND.POS
            IF INDEX(SCV.ID,"FX",1) > 0 THEN
               TEMP.ID = FIELD(SCV.ID,".",2)
               TEMP.ID = TEMP.ID [1,LEN(TEMP.ID)-1]
               IF FX.IDS.VAR THEN
                  FX.IDS.VAR := FM : SCV.ID
                  FX.IDS := FM : TEMP.ID
                  DEAL.DATE.VAR := FM : DEAL.DATE  ; *CI_10016605
               END ELSE
                  FX.IDS.VAR = SCV.ID
                  FX.IDS = TEMP.ID
                  DEAL.DATE.VAR = DEAL.DATE        ; *CI_10016605
               END
            END
         REPEAT                          ; * End of Concat File Loop

         T.FX.ID = ""
         FXCG = ""
         TEMP.ID = ""
         CNT = 0
         FX.ERR = ""
         APP.ID = ""
         CG.ID = ""

         IF FX.IDS THEN
            CG.IDS = ""
            LOOP
               APP.ID = ""
               REMOVE APP.ID FROM FX.IDS SETTING FX.POS
            WHILE APP.ID:FX.POS
               R.FX = ""
               CG.ID = ""
               GOSUB GET.CG.IDS
               IF CG.IDS THEN
                  CG.IDS := FM : CG.ID
               END ELSE
                  CG.IDS = CG.ID
               END
            REPEAT
            CG.ID = ""
            CG.POS = ""
            POS = ""
            FXCG.IDS = ""
            FXCG.ERR = ""
            FXCG.HIS.ERR =""
            R.FXCG =""
            FXCG.FXS = ""
            FXCG.FX = ""
            FX.POS = ""
            CNT = 0

            LOOP
               CG.ID = ""
               REMOVE CG.ID FROM CG.IDS SETTING CG.POS
            WHILE CG.ID:CG.POS
               ID.POS = ID.POS + 1
               FOUND = 0
               TEMP.IDS = ""
               FXCG.FXS =""
               GOSUB GET.GROUP.IDS
               IF INDEX(DUMMY(1), CG.ID,1) > 0 THEN
                  TEMP.IDS = FX.IDS.VAR<ID.POS>:VM:CG.ID : VM : DEAL.DATE.VAR<ID.POS>      ; *CI_10016605
                  IF DUMMY(1) THEN
                     DUMMY(1) :=FM:TEMP.IDS
                  END ELSE
                     DUMMY(1)=TEMP.IDS
                  END
                  CNT = CNT+1
                  IF OUT.ARRAY THEN
                     OUT.ARRAY :=FM:CNT
                  END ELSE
                     OUT.ARRAY = CNT
                  END
                  CONTINUE
               END

               IF FXCG.FXS THEN
                  FOUND = 1
                  LOOP
                     REMOVE FXCG.FX FROM FXCG.FXS SETTING FXCG.POS
                  WHILE FXCG.FX
                     LOCATE FXCG.FX IN FX.IDS<1> SETTING POS
                     THEN
                     END ELSE
                        FOUND =0
                        GOTO EXIT.LOOP.FXCG.FXS
                     END
                  REPEAT
EXIT.LOOP.FXCG.FXS:
                  IF FOUND =1 THEN
                     TEMP.IDS = FX.IDS.VAR<ID.POS>:VM:CG.ID : VM : DEAL.DATE.VAR<ID.POS>   ; *CI_10016605
                  END ELSE
                     TEMP.IDS = FX.IDS.VAR<ID.POS>:VM:"": VM : DEAL.DATE.VAR<ID.POS>       ; *CI_10016605
                  END
                  IF DUMMY(1) THEN
                     DUMMY(1) :=FM:TEMP.IDS
                  END ELSE
                     DUMMY(1)=TEMP.IDS
                  END
                  CNT = CNT+1
                  IF OUT.ARRAY THEN
                     OUT.ARRAY :=FM:CNT
                  END ELSE
                     OUT.ARRAY = CNT
                  END
               END ELSE
                  TEMP.IDS = FX.IDS.VAR<ID.POS>:VM:"": VM : DEAL.DATE.VAR<ID.POS>          ; *CI_10016605
                  IF DUMMY(1) THEN
                     DUMMY(1) :=FM:TEMP.IDS
                  END ELSE
                     DUMMY(1)=TEMP.IDS
                  END
                  CNT = CNT+1
                  IF OUT.ARRAY THEN
                     OUT.ARRAY :=FM:CNT
                  END ELSE
                     OUT.ARRAY = CNT
                  END
               END
            REPEAT
         END
      END
      RETURN
*--------------
GET.CG.IDS:
*----------
      DEAL.DATE = ''                     ; *CI_10016605
      CALL F.READ(FN.FX,APP.ID,R.FX,FP.FX,FX.ERR)
      IF NOT(FX.ERR) THEN
         CG.ID = R.FX<FX.CLOSING.ID>
         DEAL.DATE = R.FX.HIS<FX.DEAL.DATE>        ; *CI_10016605
      END ELSE
         Y.ERROR = ""
         R.FX.HIS = ""
         CALL EB.READ.HISTORY.REC(FP.FX.HIS,APP.ID,R.FX.HIS,Y.ERROR)
         IF NOT(Y.ERROR) THEN
            CG.ID = R.FX.HIS<FX.CLOSING.ID>
            DEAL.DATE = R.FX.HIS<FX.DEAL.DATE>     ; *CI_10016605
         END
      END
      RETURN
*------------------
GET.GROUP.IDS:
*------------------
      CALL F.READ(FN.FXCG,CG.ID,R.FXCG,FP.FXCG,FXCG.ERR)
      IF NOT(FXCG.ERR) THEN
         FXCG.FXS =R.FXCG<FX.CLS.GRP.TRAN.ID>
      END ELSE
         R.FXCG.HIS =""
         Y.ERROR = ""
         CALL EB.READ.HISTORY.REC(FP.FXCG.HIS,CG.ID,R.FXCG.HIS,Y.ERROR)
         IF NOT(Y.ERROR) THEN
            FXCG.FXS = R.FXCG.HIS<FX.CLS.GRP.TRAN.ID>
         END
      END
      RETURN
*-------------
   END
