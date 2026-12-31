* Version 8 15/05/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>-58</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.PM.NOS.OPEN.BAL

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.COMPANY
$INSERT I_F.PM.DLY.POSN.CLASS
$INSERT I_F.PM.ENQ.PARAM
*
* 14/10/96 - GB9601433
*            Allow for an opening date of zero
*
* 13/08/97 - GB9700938
*            fFormat to number of decimals and do not adjust
*            open balance. Format to 19 digits not 12
*

*
** Open PM.ENQ.PARAM file
*
      F.PM.ENQ.PARAM = ""
      CALL OPF("F.PM.ENQ.PARAM",F.PM.ENQ.PARAM)

*
** Read the enquiry parameter for PM.NOS
*
      PM.ENQ.PARAM.ID = "PM.NOS"
      READ.ERR = ""
      CALL F.READ("F.PM.ENQ.PARAM",
         PM.ENQ.PARAM.ID,
         R.PM.ENQ.PARAM,
         F.PM.ENQ.PARAM,
         READ.ERR)

      IF READ.ERR THEN
         R.PM.ENQ.PARAM = ""
      END

*
* Extract positive and negative indicators from the Parameter file
*
      Y = 0
      SIGN = ''
      FOR X = PM.ENQ.TAK.SIGN TO PM.ENQ.DIF.PLAC.SIGN
         Y+= 1
         BEGIN CASE
            CASE R.PM.ENQ.PARAM<X> = 'BRACKETS'
               SIGN<Y,1> = '('
               SIGN<Y,2> = ')'
            CASE R.PM.ENQ.PARAM<X> = 'MINUS'
               SIGN<Y,1> = '-'
               SIGN<Y,2> = SPACE(1)
            CASE R.PM.ENQ.PARAM<X> = 'PLUS'
               SIGN<Y,1> = '+'
               SIGN<Y,2> = SPACE(1)
            CASE 1
               SIGN<Y,1> = SPACE(1)
               SIGN<Y,2> = SPACE(1)
         END CASE
      NEXT X
*
      PM.DPC.FILE = "F.PM.DLY.POSN.CLASS"
      F.PM.DPC = ""
      CALL OPF(PM.DPC.FILE, F.PM.DPC)

* Add the current ID back onto ENQ.KEYS

      INS ID BEFORE ENQ.KEYS<1>

* Look through ENQ.KEYS for an AC... posn type

      OPEN.BAL = 0

      XX = 1
      LOOP
*
* GB9600737
*
         DP.ID = ENQ.KEYS<XX>
         DPC.ID = FIELD(DP.ID,'*',1)
         MNE = FIELD(DP.ID,'*',2)
*
* GB9600737
*
         DPC.DATE = FIELD(DPC.ID, ".", 6)
      UNTIL DPC.ID = ""
         DPC.CURRENCY = FIELD(DPC.ID,".",5)
         IF DPC.ID[1,2] = "AC" AND DPC.DATE MATCHES TODAY:VM:"1" THEN  ; * May be 1 for opening
            GOSUB READ.DPC.REC
            GOSUB GET.OPENING.BAL
            DEL ENQ.KEYS<XX>
         END ELSE
            XX += 1
         END
      REPEAT

      OPEN.FBAL = OPEN.BAL
      ROUND.TYPE = 1
      CALL EB.ROUND.AMOUNT(DPC.CURRENCY,
         OPEN.FBAL,
         ROUND.TYPE,
         "")
* GB9700938
      CCY = DPC.CURRENCY
      CCY.DECIMALS = "NO.OF.DECIMALS"
      CALL UPD.CCY(CCY,CCY.DECIMALS)
*

      IF R.PM.ENQ.PARAM THEN
         IF OPEN.FBAL < 0 THEN
            OPEN.FBAL = OPEN.FBAL * -1
            OPEN.FBAL = FMT(SIGN<3,1>:FMT(OPEN.FBAL,'R':CCY.DECIMALS:','),'R#19'):SIGN<3,2>
         END ELSE
            OPEN.FBAL = FMT(SIGN<4,1>:FMT(OPEN.FBAL,'R':CCY.DECIMALS:','),'R#19'):SIGN<4,2>
         END
      END ELSE
         IF OPEN.FBAL < 0 THEN
            OPEN.FBAL = OPEN.FBAL * -1
            OPEN.FBAL = FMT("-":FMT(OPEN.FBAL,'R':CCY.DECIMALS:','),'R#19'):" "
         END ELSE
            OPEN.FBAL = FMT("+":FMT(OPEN.FBAL,'R':CCY.DECIMALS:','),'R#19'):" "
         END
      END

      O.DATA = OPEN.BAL:">":OPEN.FBAL

* Reset ID, ENQ.KEYS and R.RECORD

      ID = ENQ.KEYS<1>
      DEL ENQ.KEYS<1>
      DPC.ID = ID
      GOSUB READ.DPC.REC
      R.RECORD = DPC.REC


      RETURN


*************************************************************************
*                          INTERNAL ROUTINES
*************************************************************************

READ.DPC.REC:
*============
*
* GB9600737
*
      IF MNE = R.COMPANY(EB.COM.MNEMONIC) THEN
         READ DPC.REC FROM F.PM.DPC, DPC.ID ELSE
            DPC.REC = ""
         END
      END ELSE
*
* For the secondary companies open the file with the menmonic set
*
         PM.CO2.DPC.FILE = "F":MNE:".PM.DLY.POSN.CLASS"
         FCO2.PM.DPC = ""
         CALL OPF(PM.CO2.DPC.FILE, FCO2.PM.DPC)
         READ DPC.REC FROM FCO2.PM.DPC, DPC.ID ELSE
            DPC.REC = ""
         END
      END
*
* GB9600737
*

      RETURN


GET.OPENING.BAL:
*===============

      VM.POS = 0
      NO.VMS = DCOUNT(DPC.REC<PM.DPC.ASST.LIAB.CD>, VM)
      LOOP
         VM.POS += 1
         ASST.OR.LIAB = DPC.REC<PM.DPC.ASST.LIAB.CD, VM.POS>
         AMT.STR = DPC.REC<PM.DPC.AMT.CODE, VM.POS>
         LOCATE "1" IN AMT.STR<1,1,1> SETTING YY THEN
            IF ASST.OR.LIAB = 2 THEN
               OPEN.BAL -= DPC.REC<PM.DPC.AMOUNT, VM.POS, YY>
            END ELSE
               OPEN.BAL += DPC.REC<PM.DPC.AMOUNT, VM.POS, YY>
            END
         END
      UNTIL VM.POS = NO.VMS
      REPEAT

      RETURN


******
   END
