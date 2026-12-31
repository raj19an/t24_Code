* Version 14 25/05/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>2390</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE LIMIT.RECALC.MM(MAT MLIM.REC, PLINE.KEY, PDATE,
         PCURR.NO, PCALL.TIME, PRETURN.CODE)
*------------------------------------------------------------------------
* This subroutine will be used to recalculate the outstandings within
* each time band for a given Credit line.
* It will be used both as an on-line module, in the case of maintenence
* changes in LIMIT, and as a batch, end of day module, to ensure that
* the credit lines are set correctly for the following working day.
*
* 11/09/98 - GB9801133
*            Don't revalue after re positioning time bands for FX type
*            limits, this un nets netting.
*
* 12/09/02 - EN_10001097
*            Conversion of error messages to error codes.
*
* 31/12/2002 - EN_10001552
*  Limit Updation at Different rates.
*  *********************************
*         Removed the 2nd value of the 1st parameter of LIMIT.REVAL.OS
*         Also handled the error returned from LIMIT.RATE.REVAL here.
*
*
* 05/02/03 - BG_100003394
*         Compilation error in jbase due to var ERROR.
*         Changed ERROR to REVAL.ERR & initialised.
*
* 17/09/04 - BG_100007206
*            Cache Read LIMIT.PARAMETER.
*------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.CUSTOMER
$INSERT I_F.LIMIT
$INSERT I_F.LIMIT.PARAMETER         ;* EN_10001552s/e
*------------------------------------------------------Dimension Matrices
      DIM MLIM.REC(LI.AUDIT.DATE.TIME)
      DIM TEMP.REC(LI.AUDIT.DATE.TIME)
*----------------------------------------------------Initialise variables
      YFROM.DATE = PDATE[7,2]:"/":PDATE[5,2]:"/":PDATE[1,4]
      YFROM.DATE = ICONV(YFROM.DATE, "D4E")
      F.LIMIT.TXNS = "" ; CALL OPF("F.LIMIT.TXNS", F.LIMIT.TXNS)
*--------------------------------------------------Read LIMIT.TXNS record
*
      YLIM.KEY = PLINE.KEY               ; * EN_10001552 S/E
*
      IF FIELD(PLINE.KEY,".",4) THEN
         YT.TXN.ID = PLINE.KEY
      END ELSE
*
* There maybe more than one transaction record to be recalculated
* (e.g 2.009100.01 may have figures of 2.009100.01.1 and 2.009100.01.2):
         YT.TXN.ID = "" ; YR.LIMIT.LIABILITY = "" ; F.LIMIT.LIABILITY = ""
         CALL OPF ("F.LIMIT.LIABILITY", F.LIMIT.LIABILITY)
         CALL F.READ ("F.LIMIT.LIABILITY", FIELD(PLINE.KEY,".",1),
            YR.LIMIT.LIABILITY, F.LIMIT.LIABILITY, ETEXT)
         LOOP WHILE YR.LIMIT.LIABILITY DO
            IF FIELD(YR.LIMIT.LIABILITY<1>,".",4) THEN
               IF FIELD(YR.LIMIT.LIABILITY<1>,".",1,3) = PLINE.KEY THEN
                  YT.TXN.ID<-1> = YR.LIMIT.LIABILITY<1>
               END
            END
            DEL YR.LIMIT.LIABILITY<1>
         REPEAT
         IF NOT(YT.TXN.ID) THEN
            YT.TXN.ID = PLINE.KEY:".":FIELD(PLINE.KEY,".",1)
         END
      END
*---------------------------------------------------Clear previous values
      YCOUNT.TB = COUNT(MLIM.REC(LI.TIME.CODE),VM)+1
      FOR YAV = 1 TO YCOUNT.TB
         MLIM.REC(LI.OS.CCY)<1,YAV> = "" ; MLIM.REC(LI.OS.AMT)<1,YAV> = ""
         MLIM.REC(LI.AVAIL.AMT)<1,YAV> = ""
      NEXT YAV
*--------------------------------------------------------Process each txn
      R.LIMIT.PARAM = '' ; ER =''
      CALL CACHE.READ('F.LIMIT.PARAMETER','SYSTEM',R.LIMIT.PARAM,ER)
      UPD.RATE = R.LIMIT.PARAM<LI.PAR.UPDATE.RATE>

      LOOP WHILE YT.TXN.ID DO
         YTXN.ID = YT.TXN.ID<1> ; DEL YT.TXN.ID<1> ; YR.TXNS = ""
* EN_10001552s
* If UPDATE.RATE in LIMIT.PARAMETER is set to YES, then revalaution
* happens based on the rate mention in CONVERT.RATE field in the
* LOWEST.LIM.REF record by calling LIMIT.RATE.REVAL which does the
* revaluation.
         IF UPD.RATE = 'YES' THEN
            GOSUB CALC.REVAL.RATE
            RETURN                       ; * Main return
         END ELSE                        ; * EN_10001552e
            CALL F.READ ("F.LIMIT.TXNS", YTXN.ID, YR.TXNS, F.LIMIT.TXNS,
               ETEXT)
            IF ETEXT THEN ETEXT = "" ; YR.TXNS = ""
            LOOP
               YTXN = YR.TXNS<1>
            WHILE YTXN DO
               DEL YR.TXNS<1>
               IF FIELD(YTXN,"\",1)[1,2] <> "AC" THEN
                  YTXN.DATE = FIELD(YTXN,"\",4)
                  YTXN.AMT = FIELD(YTXN,"\",3)
                  YTXN.CCY = FIELD(YTXN,"\",2)
                  IF YTXN.DATE > 999 THEN
                     YTXN.DATE = YTXN.DATE[7,2]:"/":YTXN.DATE[5,2]:"/":YTXN.DATE[1,4]
                     YTXN.DATE = ICONV(YTXN.DATE, "D4E")
                     YTXN.DATE = YTXN.DATE - YFROM.DATE
                  END
*
                  IF MLIM.REC(LI.TIME.CODE) THEN
                     LOCATE YTXN.DATE IN MLIM.REC(LI.TIME.CODE)<1,2> BY "AR" SETTING YTIME.IX ELSE
                        IF YTIME.IX > YCOUNT.TB THEN
                           ETEXT ="LI.RTN.INSUFF.TIME.BAND"
                           PRETURN.CODE = 15 ; GOSUB ERROR.ROUTINE
                           IF YEXIT.PROGRAM = "Y" THEN RETURN          ; * end of pgm
                           YTIME.IX = YCOUNT.TB
                        END
                     END
                  END
*----------------------------------------------------Update overall total
                  LOCATE YTXN.CCY IN MLIM.REC(LI.OS.CCY)<1,1,1> BY "AL" SETTING YIX ELSE
                     MLIM.REC(LI.OS.CCY) = INSERT(MLIM.REC(LI.OS.CCY),1,1,YIX,YTXN.CCY)
                     MLIM.REC(LI.OS.AMT) = INSERT(MLIM.REC(LI.OS.AMT),1,1,YIX,YTXN.AMT)
                     YIX = 0
                  END
                  IF YIX THEN
                     MLIM.REC(LI.OS.AMT)<1,1,YIX> = MLIM.REC(LI.OS.AMT)<1,1,YIX> + YTXN.AMT
                  END
*--------------------------------------------------Update time band total
                  IF YCOUNT.TB > 1 THEN
                     LOCATE YTXN.CCY IN MLIM.REC(LI.OS.CCY)<1,YTIME.IX,1> BY "AL" SETTING YIX ELSE
                        MLIM.REC(LI.OS.CCY) = INSERT(MLIM.REC(LI.OS.CCY),1,YTIME.IX,YIX,YTXN.CCY)
                        MLIM.REC(LI.OS.AMT) = INSERT(MLIM.REC(LI.OS.AMT),1,YTIME.IX,YIX,YTXN.AMT)
                        YIX = 0
                     END
                     IF YIX THEN
                        MLIM.REC(LI.OS.AMT)<1,YTIME.IX,YIX> = MLIM.REC(LI.OS.AMT)<1,YTIME.IX,YIX> + YTXN.AMT
                     END
                  END
               END
            REPEAT
         END                             ; * EN_10001552s/e
      REPEAT
*
* GB9801133 - Don't need to revalue for FX, done in LIMIT.REVALUATION
*
      IF MLIM.REC(LI.FX.OR.TIME.BAND) = "FX" THEN RETURN
*
*
* All transactions have been repositioned within the correct time bands
*
* -------------------------------------------------Revalue each time band
      YCFWD.AMT = 0
      FOR YAV = YCOUNT.TB TO 1 STEP-1
         PLIM.CCY = MLIM.REC(LI.LIMIT.CURRENCY)
         PCCY.LIST = MLIM.REC(LI.OS.CCY)<1,YAV>
         PAMT.LIST = MLIM.REC(LI.OS.AMT)<1,YAV>
         PREVAL.TOTAL = 0 ; PTXN.TOTAL = 0
*
* EN_10001552 - removed changes made to LIMIT.REVAL.OS, as this is
* handled in LIMIT.RATE.REVAL
         CALL LIMIT.REVAL.OS (PLIM.CCY, PCCY.LIST, PAMT.LIST, "", "",
            PREVAL.TOTAL, PTXN.TOTAL)
         PLIM.CCY = PLIM.CCY
*
         IF PREVAL.TOTAL THEN MLIM.REC(LI.TOTAL.OS)<1,YAV> = PREVAL.TOTAL
            ELSE MLIM.REC(LI.TOTAL.OS)<1,YAV> = ""
         IF MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> <> "" THEN
            YAMT = MLIM.REC(LI.ONLINE.LIMIT)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.TAKEN)<1,YAV> + MLIM.REC(LI.SUB.ALLOC.GIVEN)<1,YAV> + MLIM.REC(LI.COMMT.AMT.AVAIL)<1,YAV> + MLIM.REC(LI.TOTAL.OS)<1,YAV> + YCFWD.AMT
            IF YAV > 2 AND YAMT > 0 THEN YCFWD.AMT = YAMT ; YAMT = ""
               ELSE YCFWD.AMT = 0
            IF NOT(YAMT) THEN
               YAMT = "" ; IF MLIM.REC(LI.TOTAL.OS)<1,YAV> THEN YAMT = 0
            END
            MLIM.REC(LI.AVAIL.AMT)<1,YAV> = YAMT
         END
      NEXT YAV
      RETURN                             ; * end of pgm
*
*************************************************************************
*
ERROR.ROUTINE:
*
      YEXIT.PROGRAM = "N"
      IF PCALL.TIME = "U" OR PCALL.TIME = "B" THEN
         IF NOT(PCURR.NO) THEN R.NEW(V-9) = "" ; PCURR.NO = 1
* when curr.no = 0 then delete previous override lines
         YTXT = ETEXT ; CALL TXT (YTXT)
         R.NEW(V-9)<1,PCURR.NO> = YTXT ; PCURR.NO += 1 ; RETURN
      END
*
      IF PCALL.TIME = "E" THEN YEXIT.PROGRAM = "Y" ; RETURN
*
      IF NOT(PCURR.NO) THEN CALL STORE.OVERRIDE(PCURR.NO)
      TEXT = ETEXT ; CALL STORE.OVERRIDE(PCURR.NO)
      IF TEXT = "NO" THEN YEXIT.PROGRAM = "Y"
         ELSE PRETURN.CODE = 0
*
      RETURN
*************************************************************************
*EN_10001552s
CALC.REVAL.RATE:
*
      MAT TEMP.REC = MAT MLIM.REC
      REVAL.ERR = ''                     ; * BG_100003394 S
      CALL LIMIT.RATE.REVAL(YLIM.KEY,MAT TEMP.REC,PCCY.LIST,PAMT.LIST,PREVAL.TOTAL,PTXN.TOTAL,REVAL.ERR)
      IF REVAL.ERR THEN
         ETEXT = REVAL.ERR<1> ; PRETURN.CODE = REVAL.ERR<2>  ; * BG_100003394 E
         GOSUB ERROR.ROUTINE
         IF YEXIT.PROGRAM = "Y" THEN RETURN
      END
      MAT MLIM.REC = MAT TEMP.REC
      RETURN                             ; * EN_10001552e
*************************************************************************
   END
