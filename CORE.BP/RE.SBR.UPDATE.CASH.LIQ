* Version 3 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>210</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE RE.SBR.UPDATE.CASH.LIQ
*
*=======================================================================*
*   Subroutine to update the cash liquidity details. Reads file created *
*   by RE.RETURN.EXTRACT and updates the RE.SBR.LIQUIDITY file. This    *
*   file stores the closing balance for each line of the Cash liquidity *
*   report. Accumulated daily closing balance for period of a month are *
*   also written on to this file.                                       *
*   Period is considered from 20th of the first month to the 19th of    *
*   the next month.                                                     *
*=======================================================================*
*
*   Inserts...
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.DATES
*
$INSERT I_F.RE.SBR.LIQUIDITY
$INSERT I_F.RE.SBR.SBPARAMS
*
      EQU RE.INT.CURR TO 1
      EQU RE.INT.NARR TO 2
      EQU RE.INT.LCY.AMT TO 3
      EQU RE.INT.CCY.AMT TO 4
*
MAIN.PARA:
*========
*
      GOSUB INIT.PARA:
*
      GOSUB ACCUM.BALANCES:
*
      GOSUB UPDATE.LIQ.FILE:
*
      RETURN
*
*=======================================================================*
INIT.PARA:
*=========
*
*  Initialises variables, open files...
*
      Y.NARR.ARRAY = ""
      Y.NARR.ARRAY = "01":FM:"02":FM:"03":FM:"04":FM:"07":FM:"08":FM:"09":FM:"10"
      Y.BAL.ARRAY = "0":FM:"0":FM:"0":FM:"0":FM:"0":FM:"0":FM:"0":FM:"0"
*
*  Force update of RE.SBR.LIQUIDITY for each of these 8 narratives.
*
      F.SBPARAMS = ""
      CALL OPF("F.RE.SBR.SBPARAMS",F.SBPARAMS)
      READV Y.RPT.NAME FROM F.SBPARAMS, "SBPARAM",RE.SBP.CASH.LIQ.REPORT
      ELSE
         Y.RPT.NAME = ""
      END
*
      IF Y.RPT.NAME = "" THEN
         TEXT = "SBPARAM RECORD NOT SET UP PROPERLY IN F.RE.SBR.SBPARAMS"
         GOTO FATAL.ERROR:
      END
*
      Y.RPT.NAME = FIELD(Y.RPT.NAME,'.',1)
*
      F.LIQ.FILE = ""
      CALL OPF("F.RE.SBR.LIQUIDITY",F.LIQ.FILE)
*
      YF.INTER.FILE = "F.RE.CRF.":Y.RPT.NAME
      F.RPT.FILE = ""
      CALL OPF(YF.INTER.FILE:FM:"NO.FATAL.ERROR",F.RPT.FILE)
*
      IF ETEXT THEN
         TEXT = "PLEASE RUN RE.RETURN.EXTRACT FOR ":Y.RPT.NAME
         GOTO FATAL.ERROR:
      END
*
      RETURN
*
*=======================================================================*
*
ACCUM.BALANCES:
*=============
*
*  Goes through the report file and accumulates the balances for each
*  narrative in an array.
*
      SELECT F.RPT.FILE
      LOOP
         READNEXT YID.INT ELSE NULL
      WHILE YID.INT
         READ YREC.INT FROM F.RPT.FILE, YID.INT ELSE NULL
         Y.NARR = YREC.INT<RE.INT.NARR>
         Y.NARR = FIELD(Y.NARR,' ',1)
         Y.BAL = YREC.INT<RE.INT.LCY.AMT>
         LOCATE Y.NARR IN Y.NARR.ARRAY<1> SETTING YPOS ELSE
            INS Y.NARR BEFORE Y.NARR.ARRAY<YPOS>
            INS "" BEFORE Y.BAL.ARRAY<YPOS>
         END
*
         Y.BAL.ARRAY<YPOS> = Y.BAL.ARRAY<YPOS> + Y.BAL
      REPEAT
      RETURN
*
*=======================================================================*
UPDATE.LIQ.FILE:
*==============
*
      IF Y.NARR.ARRAY = "" THEN RETURN
*
      GOSUB LIST.DATES:
*
      LOOP
         REMOVE Y.CURR.NARR FROM Y.NARR.ARRAY SETTING Y.INDEX.1
      WHILE Y.CURR.NARR
         Y.CURR.BAL = Y.BAL.ARRAY<1>
         GOSUB CALC.WRITE.BALANCES:
         DEL Y.BAL.ARRAY<1>
      REPEAT
      RETURN
*
*=======================================================================*
*
LIST.DATES:
*=========
*
*  List all days between today and next working day. ( Calendar days )
*
      YT.DATE = TODAY
      YEND.DATE = R.DATES(EB.DAT.NEXT.WORKING.DAY)
*
      YNO.OF.DATES = 0
      Y.DATES = ""
*
      LOOP
      WHILE YT.DATE LT YEND.DATE
         Y.DATES<-1> = YT.DATE
         YNO.OF.DATES += 1
         CALL CDT("",YT.DATE,"+1C")
      REPEAT
      RETURN
*
*=======================================================================*
*
CALC.WRITE.BALANCES:
*==================
*
      Y.LIQ.ID = "CL.":FIELD(Y.CURR.NARR,' ',1)
      READ Y.LIQ.REC FROM F.LIQ.FILE, Y.LIQ.ID ELSE Y.LIQ.REC = ""
      Y.LIQ.REC<RE.LIQ.DATE.LAST.UPDATE> = TODAY
      Y.LIQ.REC<RE.LIQ.CLOSING.BALANCE> = Y.CURR.BAL
*
      FOR Y.I = 1 TO YNO.OF.DATES
         Y.CURR.DATE = Y.DATES<Y.I>
         Y.LIQ.REC<RE.LIQ.CUM.CURR.PRD.BAL> = Y.LIQ.REC<RE.LIQ.CUM.CURR.PRD.BAL> + Y.CURR.BAL
         IF Y.CURR.DATE[2] = "19" THEN
            Y.CURR.MONTH = Y.CURR.DATE[5,2]
            GOSUB MONTH.END.PROCESSING:
         END
*
      NEXT Y.I
*
      WRITE Y.LIQ.REC TO F.LIQ.FILE, Y.LIQ.ID
*
      RETURN
*
*=======================================================================*
MONTH.END.PROCESSING:
*====================
*
*  On the 19th move the curr accumulated balances to prev months
*  and store the closing balance as of 19th in the file.
*
      Y.LIQ.REC<RE.LIQ.CUM.PREV.PRD.BAL> = Y.LIQ.REC<RE.LIQ.CUM.CURR.PRD.BAL>
      Y.LIQ.REC<RE.LIQ.PREV.PRD.4.BAL> = Y.LIQ.REC<RE.LIQ.PREV.PRD.3.BAL>
      Y.LIQ.REC<RE.LIQ.PREV.PRD.3.BAL> = Y.LIQ.REC<RE.LIQ.PREV.PRD.2.BAL>
      Y.LIQ.REC<RE.LIQ.PREV.PRD.2.BAL> = Y.LIQ.REC<RE.LIQ.PREV.PRD.1.BAL>
      Y.LIQ.REC<RE.LIQ.PREV.PRD.1.BAL> = Y.CURR.BAL
      Y.LIQ.REC<RE.LIQ.CUM.CURR.QRTR.BAL> = Y.LIQ.REC<RE.LIQ.CUM.CURR.QRTR.BAL> + Y.LIQ.REC<RE.LIQ.CUM.CURR.PRD.BAL>
      IF MOD(Y.CURR.MONTH,3) = 0 THEN
*
*  Update quarterly balances..
*
         Y.LIQ.REC<RE.LIQ.CUM.PREV.QRTR.BAL> = Y.LIQ.REC<RE.LIQ.CUM.CURR.QRTR.BAL>
         Y.LIQ.REC<RE.LIQ.CUM.CURR.QRTR.BAL> = 0
      END
      Y.LIQ.REC<RE.LIQ.CUM.CURR.PRD.BAL> = 0.00
      RETURN
*
*=======================================================================*
FATAL.ERROR:
*==========
*
      CALL FATAL.ERROR("RE.SBR.UPDATE.CASH.LIQ")
*
*=======================================================================*
*               End   Of   Program .........                            *
*=======================================================================*
   END
