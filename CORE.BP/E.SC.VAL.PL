* Version 7 22/05/01  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>449</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.SC.VAL.PL
*
************************************************************
*
*    SUBROUTINE TO CALCULATE PORTFOLIO GRAND TOTAL IN REF.CCY
*
************************************************************
*
$INSERT I_COMMON
$INSERT I_ENQUIRY.COMMON
$INSERT I_EQUATE
$INSERT I_F.SEC.ACC.MASTER
*
*
******************************************************************
*
*   LOCAL1 = REF.CCY * EQUATED IN E.SC.VAL.REF.CCY
*
*
********************************************************************
*
      REF.CCY = LOCAL1
      IF O.DATA THEN RETURN
*
      F.SC.VAL.POSITIONS = ''
      CALL OPF('F.SC.VAL.POSITIONS',F.SC.VAL.POSITIONS)
      F.SC.POS.ASSET = ''
      CALL OPF('F.SC.POS.ASSET',F.SC.POS.ASSET)
*
      SEC.ACC.NO = FIELD(ID,'.',1,1)
      TOT.ARRAY = ''
*
*
      CCY2 = REF.CCY
*
      R.SC.VAL = '' ; ETEXT = ''
      CALL F.READ('F.SC.VAL.POSITIONS',SEC.ACC.NO,R.SC.VAL,F.SC.VAL.POSITIONS,ETEXT)
      IF ETEXT THEN O.DATA = 1 ; RETURN
*
      ASSET.KEYS = R.SC.VAL
*
      LOOP
         REMOVE K.SC.POS.ASSET FROM ASSET.KEYS SETTING END.ASSET
         R.SC.POS.ASSET = '' ; ETEXT = ''
         CALL F.READ('F.SC.POS.ASSET',K.SC.POS.ASSET,R.SC.POS.ASSET,F.SC.POS.ASSET,ETEXT)
         IF ETEXT THEN O.DATA = 1 ; RETURN
         COUNT.RECS = COUNT(R.SC.POS.ASSET<1>,VM) + (R.SC.POS.ASSET NE '')
*
         FOR REC.NO = 1 TO COUNT.RECS
            SEC.CCY = R.SC.POS.ASSET<3,REC.NO>
            CCY1 = SEC.CCY
*
            IF CCY1 = CCY2 THEN
               IF R.SC.POS.ASSET<1,REC.NO>[1,2] NE 'FX' THEN
                  TOT.ARRAY<1,-1> = R.SC.POS.ASSET<7,REC.NO>
               END
            END ELSE
               VAL1 = R.SC.POS.ASSET<7,REC.NO>
               VAL2 = ''
               RET.CODE = '' ; RATE = ''
               CALL EXCHRATE("1",CCY1,VAL1,CCY2,VAL2,'',RATE,'','',RET.CODE)
               IF NOT(ETEXT) AND NOT(RET.CODE<2>) THEN
                  TOT.ARRAY<1,-1> = VAL2
               END ELSE
                  TOT.ARRAY<1,-1> = 1
               END
            END
*
         NEXT REC.NO
*
      WHILE END.ASSET DO REPEAT
*
      O.DATA = SUM(TOT.ARRAY)
*
      RETURN
*
   END
