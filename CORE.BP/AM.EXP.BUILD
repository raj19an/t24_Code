* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>1150</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.EXP.BUILD(SAM.LIST,EXTRACT.DATE,R.AM.EXPOSURE,R.AM.POS)      ; * EN_10002645 S/E



!-----------------------------------------------------------------------!
!                                                                       !
!       Date of Written : 01/05/03                                    !
!       Author          : AM - Team, Chennai                          !
!         Release       : G14.0.00                                    !
!                                                                       !
! Routine which returns  Economic exposure for all the instuments       !
! ina portfolio for a given date                                        !
!                                                                       !
! Modifications :-                                                      !
! ________________                                                      !
! dd/mm/yy - Comment                                                    !
!-----------------------------------------------------------------------!


* 19/07/2003 - BG_100004535
*               A check whether the product level exposure routines
*               are returning null values.
*
* 17/07/03 - BG_100004759
*               ETEXT if checked after opening all files
*
*  28/05/2004 - EN_10002270
*
* This routine has been changed as a part back value file optimisation enhancement
* Apart from the file access changes ( SC.VEH.YYYYMM to AM.VEH.MM)
* there are no changes to existing functionality
*
* 25/08/05 - EN_10002645
*            Exposure calculation for Institutional constraints
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.SC.VALUATION.EXTRACT
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_AM.EXPOSURE
$INSERT I_F.AM.POS  ;* EN_10002645 S/E

      IF NOT(SAM.LIST) OR NOT(EXTRACT.DATE) THEN RETURN
      GOSUB OPEN.FILES
      IF NOT(ETEXT) THEN                 ; * BG_100004759
         GOSUB MAIN.PROCESSOR
      END

      RETURN



*~~~~~~~~~~~~~~~~~~~~~~~
MAIN.PROCESSOR:
*~~~~~~~~~~~~~~~~~~~~~~~

      LOOP
         REMOVE PORTID FROM SAM.LIST SETTING FND.PS

      UNTIL PORTID = ''

         CALL DBR('SEC.ACC.MASTER':FM:SC.SAM.REFERENCE.CURRENCY,PORTID,REF.CCY)
! If extract date is past, then SC.VEH.PORT.DATE.CON to be read     !

         IF R.AM.POS THEN                ; * EN_10002645 S
            APPL = R.AM.POS<AM.POS.APPLICATION>
            GOSUB GET.EXP.APP.RTN
            IF EXP.APP.ROUTINE THEN
               CALL @EXP.APP.ROUTINE('',R.AM.POS,R.AM.EXPOSURE)
            END
         END ELSE                        ; * EN_10002645 E
            IF EXTRACT.DATE EQ TODAY THEN
               CONCAT.ID = PORTID
            END
            ELSE
               CONCAT.ID = PORTID:'.':EXTRACT.DATE
            END

            CALL F.READ(FN.CONCAT,CONCAT.ID,R.KEYS,FP.CONCAT,CNT.ERR)
            TOTAL.KEYS = DCOUNT(R.KEYS,FM)
            R.INSTRUMENTS = ''
            R.AM.EXPOSURE = ''
            FOR I = 1 TO TOTAL.KEYS
               R.AM.EXP = ''
               CALL F.READ(FN.VAL.FILE,R.KEYS<I>,R.SC.VAL,FP.VAL.FILE,CNT.ERR)
               APPL = R.SC.VAL<SC.VEX.APPLICATION>
               GOSUB GET.EXP.APP.RTN
               IF EXP.APP.ROUTINE THEN
                  R.AM.EXP = ''          ; * BG_100004535
                  CALL @EXP.APP.ROUTINE(R.KEYS<I>,R.SC.VAL,R.AM.EXP)
                  IF NOT(R.AM.EXP) THEN CONTINUE   ; * BG_100004535
                  NO.OF.REC = DCOUNT(R.AM.EXP<AM.EXP.SAM.CODE>,VM)
                  TEMP.CPT = ''
                  TEMP.LINK = ''
                  IF R.SC.VAL<SC.VEX.APPLICATION> = "FX" AND NO.OF.REC = 2 THEN
                     INSTRUMENT.CODE = FIELD(R.KEYS<I>,'.',2)
                  END
                  ELSE
                     INSTRUMENT.CODE = R.SC.VAL<SC.VEX.SECURITY.NO>
                  END

                  YLINK = ROW.COUNTER + 1
                  FOR J = 1 TO NO.OF.REC
                     GOSUB ENQUIRY.ROWS.GENERATOR
                  NEXT J

                  CONVERT ' ' TO '' IN TEMP.LINK
                  IF R.AM.EXPOSURE THEN
                     R.AM.EXPOSURE<AM.EXP.CPT> := VM:TEMP.CPT
                     R.AM.EXPOSURE<AM.EXP.LINK> := VM:TEMP.LINK
                     R.AM.EXPOSURE<AM.EXP.SAM.CODE> := VM:R.AM.EXP<AM.EXP.SAM.CODE>
                     R.AM.EXPOSURE<AM.EXP.TYPE> := VM:R.AM.EXP<AM.EXP.TYPE>
                     R.AM.EXPOSURE<AM.EXP.APPLICATION> := VM:R.AM.EXP<AM.EXP.APPLICATION>
                     R.AM.EXPOSURE<AM.EXP.OPTION> := VM:R.AM.EXP<AM.EXP.OPTION>
                     R.AM.EXPOSURE<AM.EXP.CODE> := VM:R.AM.EXP<AM.EXP.CODE>
                     R.AM.EXPOSURE<AM.EXP.VALUATION> := VM:R.AM.EXP<AM.EXP.VALUATION>
                     R.AM.EXPOSURE<AM.EXP.CURRENCY> := VM:R.AM.EXP<AM.EXP.CURRENCY>
                     R.AM.EXPOSURE<AM.EXP.SC.VAL.KEY> := VM:R.AM.EXP<AM.EXP.SC.VAL.KEY>
                  END
                  ELSE
                     R.AM.EXPOSURE<AM.EXP.CPT> = TEMP.CPT
                     R.AM.EXPOSURE<AM.EXP.LINK> = TEMP.LINK
                     R.AM.EXPOSURE<AM.EXP.SAM.CODE> = R.AM.EXP<AM.EXP.SAM.CODE>
                     R.AM.EXPOSURE<AM.EXP.TYPE> = R.AM.EXP<AM.EXP.TYPE>
                     R.AM.EXPOSURE<AM.EXP.APPLICATION> = R.AM.EXP<AM.EXP.APPLICATION>
                     R.AM.EXPOSURE<AM.EXP.OPTION> = R.AM.EXP<AM.EXP.OPTION>
                     R.AM.EXPOSURE<AM.EXP.CODE> = R.AM.EXP<AM.EXP.CODE>
                     R.AM.EXPOSURE<AM.EXP.VALUATION> = R.AM.EXP<AM.EXP.VALUATION>
                     R.AM.EXPOSURE<AM.EXP.CURRENCY> = R.AM.EXP<AM.EXP.CURRENCY>
                     R.AM.EXPOSURE<AM.EXP.SC.VAL.KEY> = R.AM.EXP<AM.EXP.SC.VAL.KEY>
                  END
               END
            NEXT I
         END
      REPEAT
      RETURN



*~~~~~~~~~~~~~~~~~~~~~~~
ENQUIRY.ROWS.GENERATOR:
*~~~~~~~~~~~~~~~~~~~~~~~

      ROW.COUNTER += 1


      IF TEMP.CPT THEN
         TEMP.CPT := VM:ROW.COUNTER
      END
      ELSE
         TEMP.CPT = ROW.COUNTER
      END


      IF J NE 1 THEN ROW.LINK = YLINK ELSE ROW.LINK = ' '

      IF TEMP.LINK THEN
         TEMP.LINK := VM:ROW.LINK
      END
      ELSE
         TEMP.LINK = ROW.LINK
      END

      RETURN


*~~~~~~~~~~~~~~~~~~~~~~~
OPEN.FILES:
*~~~~~~~~~~~~~~~~~~~~~~~


      R.KEYS = ''
      CNT.ERR = ''
      ROW.COUNTER = 0
      R.AM.EXPOSURE = ''
      FP.VAL.FILE = ''
      FP.CONCAT = ''
      REF.CCY = ''
      ETEXT = ''                         ; * EN_10002270 S/E
      R.AM.EXP = ''                      ; * EN_10002645 S/E


      SAM.ID = SAM.LIST<1>

      AM.POS = @FALSE

      IF INDEX(SAM.ID,'.',1) THEN AM.POS = @TRUE


      IF EXTRACT.DATE EQ TODAY THEN
         FN.VAL.FILE = 'F.SC.VALUATION.EXTRACT'
         FN.CONCAT = 'F.SC.VALUATION.EXTRACT.CONCAT'
         CALL OPF(FN.VAL.FILE,FP.VAL.FILE)         ; * EN_10002270 S/E
      END ELSE
         FN.CONCAT = 'F.SC.VEH.PORT.DATE.CON'
         FN.VAL.FILE = 'F.AM.VEH'
         CALL AM.OPEN.VEH(FN.VAL.FILE,EXTRACT.DATE,FP.VAL.FILE,"")     ; * EN_10002270 S/E
      END

      CALL OPF(FN.CONCAT,FP.CONCAT)


      RETURN

* ===============================================================
* EN_10002645 S
GET.EXP.APP.RTN:
*===============

      BEGIN CASE

         CASE APPL = 'FX'
            EXP.APP.ROUTINE = 'AM.EXP.CALC.FX'

         CASE APPL = 'DX'
            EXP.APP.ROUTINE = 'AM.EXP.CALC.DX'

         CASE OTHERWISE
            EXP.APP.ROUTINE = 'AM.EXP.CALC.DF'

      END CASE
      RETURN
* EN_10002645 E
* ===============================================================
   END
