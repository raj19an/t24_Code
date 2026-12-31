* Version 5 15/05/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>1475</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE RE.SBR.PRINT.CASH.LIQ
*
*   Subroutine to print the Cash liquidity report ( SWISS NATIONAL
*   BANIK REPORTING ) from RE.SBR.LIQUIDITY file.
*
$INSERT I_COMMON
$INSERT I_EQUATE
*
$INSERT I_F.COMPANY
$INSERT I_F.DATES
$INSERT I_F.RE.STAT.REPORT.HEAD
$INSERT I_F.RE.STAT.LINE.CONT
$INSERT I_F.RE.SBR.SBPARAMS
*
MAIN.PARA:
*========
*
      GOSUB INITIALISATION:
*
      GOSUB PROCESS.PARA:
*
      CALL PRINTER.OFF
      CALL PRINTER.CLOSE(Y.RPT.ID,YPRT.UNIT,"")
      RETURN
*
INITIALISATION:
*=============
*
      GOSUB OPEN.FILES:
*
      READ Y.SBPARAMS FROM F.SBPARAMS, "SBPARAM" ELSE
         TEXT = "RECORD MISSING IN RE.SBR.SBPARAMS. ID = SBPARAM"
      END
*
      Y.CASH.LIQ.RPT = Y.SBPARAMS<RE.SBP.CASH.LIQ.REPORT>
      GOSUB SET.UP.HEADINGS:
*
      Y.LINE.ARRAY = "01":FM:"02":FM:"03":FM:"04":FM:"05":FM:"06":FM:"07":FM:"08":FM:"09":FM:"10":FM:"11":FM:"12":FM:"13"
      Y.PERCENTAGE.LINES = "04":FM:"06"
      Y.PERCENTAGE.VALUES = Y.SBPARAMS<RE.SBP.CASH.PRCNTGS>
      CONVERT VM TO FM IN Y.PERCENTAGE.VALUES
      Y.OUT.LINES = ""
      Y.OUT.AMTS = ""
      Y.ARRAY.1 = "01":VM:"02":VM:"03":VM:"04":VM:"07":VM:"08":VM:"09":VM:"10"
      Y.ARRAY.2 = "2":VM:"2":VM:"2":VM:"2":VM:"1":VM:"1":VM:"1":VM:"1"
      Y.ARRAY.AMT = ""
      CALL RE.SBR.CALC.LINE.AMT(Y.ARRAY.1,Y.ARRAY.2,Y.ARRAY.AMT)
*
      Y.RPT.ID = "SBR.CASH.LIQ"
      YPRT.UNIT = 2
      CALL PRINTER.ON(Y.RPT.ID,YPRT.UNIT)
*
      RETURN
*
OPEN.FILES:
*=========
*
      F.SBPARAMS = ""
      CALL OPF("F.RE.SBR.SBPARAMS",F.SBPARAMS)
*
      YF.RE.STAT.LINE.CONT = "F.RE.STAT.LINE.CONT"
      F.RE.SLC = ""
      CALL OPF(YF.RE.STAT.LINE.CONT,F.RE.SLC)
*
      RETURN
*
SET.UP.HEADINGS:
*==============
*
      Y.REPORT = Y.CASH.LIQ.RPT
      Y1.FILE = "F.RE.STAT.REPORT.HEAD" ; F.RE.STAT.REPORT.HEAD = ""
      Y.FILE.INP = Y1.FILE:FM:"NO.FATAL.ERROR"
      CALL OPF(Y.FILE.INP,F.RE.STAT.REPORT.HEAD)
      Y1.FILE = Y.FILE.INP<1>

      IF ETEXT THEN

*---- File Open Error

         TEXT = Y1.FILE:" OPEN ERROR"
         GOTO FATAL.ERROR:
         RETURN
      END

      READ Y1.REC FROM F.RE.STAT.REPORT.HEAD,Y.REPORT
      ELSE
         Y1.REC = ""
         TEXT = Y.REPORT:' MISSING IN F.RE.STAT.REPORT.HEAD'
         GOTO FATAL.ERROR:
      END

*---- Store Heading according to the Language used

      IF Y1.REC<RE.SRH.HEADING,LNGG> <> "" THEN
         YP.TITLE = Y1.REC<RE.SRH.HEADING,LNGG>
      END ELSE
         YP.TITLE = Y1.REC<RE.SRH.HEADING,1>
      END

*----


*---- Store Company Name and other details

      YP.COMPANY.NAME = R.COMPANY(EB.COM.COMPANY.NAME)
      YP.UNIT.NAME = R.COMPANY(EB.COM.STAT.REP.NAME)
      YP.UNIT.AREA = R.COMPANY(EB.COM.STAT.REP.AREA)
      YP.DELIVERY = R.COMPANY(EB.COM.STAT.REP.DELIV)

*---- Initialise report date and page counts

      YP.PAGE.COUNT = 0
      YP.LINES.PER.PAGE = 60

*---- Number of lines per page is now set to 60

      YP.LINE.COUNT = YP.LINES.PER.PAGE + 1
      YP.PAGE.COUNT = 0
      YP.DATE = TIMEDATE()
      YP.DATE[6,3] = " ON"

*---- As SECS. are not required to be printed

*---- set print date depending on whether on-line or batch
*     for on-line print use last working day

      YPROC.DATE = R.DATES(EB.DAT.LAST.WORKING.DAY)
      IF RUNNING.UNDER.BATCH THEN
         YPROC.DATE = TODAY
      END ELSE
         IF YPROC.DATE = "" THEN
            F.DATES = ""
            CALL OPF("F.DATES",F.DATES)
            READV YPROC.DATE FROM F.DATES,ID.COMPANY,EB.DAT.LAST.WORKING.DAY
            ELSE
               TEXT = "DATES REC MISSING IN F.DATES"
               GOTO FATAL.ERROR:
            END
         END
      END
*
*  Period for which the report is printed.
*
      Y.DATE.PROC = TODAY
      IF RUNNING.UNDER.BATCH THEN
         Y.DATE.PROC = R.DATES(EB.DAT.NEXT.WORKING.DAY)
      END
*
      YEND.MM = Y.DATE.PROC[5,2]
      YEND.YY = Y.DATE.PROC[1,4]
      YEND.DD = "19"
      IF Y.DATE.PROC[2] LE 19 THEN
         YEND.MM = YEND.MM - 1
         IF YEND.MM = 0 THEN
            YEND.MM = 12
            YEND.YY = YEND.YY - 1
         END
      END
      IF LEN(YEND.MM) = 1 THEN YEND.MM = "0":YEND.MM
*
      YEND.PRD.DATE = YEND.YY:YEND.MM:YEND.DD
      YSTART.PRD.DATE = YEND.PRD.DATE
      CALL CDT('',YSTART.PRD.DATE,'-31C')
      YSTART.PRD.DATE = YSTART.PRD.DATE[1,6]:'20'
*
      YP.END.DATE = YEND.PRD.DATE
      YP.END.DATE = ICONV((YP.END.DATE[7,2]:"/":YP.END.DATE[5,2]:"/":YP.END.DATE[1,4]),"DE")
      YP.END.DATE = OCONV(YP.END.DATE,"D")
*
      YP.START.DATE = YSTART.PRD.DATE
      YP.START.DATE = ICONV((YP.START.DATE[7,2]:"/":YP.START.DATE[5,2]:"/":YP.START.DATE[1,4]),"DE")
      YP.START.DATE = OCONV(YP.START.DATE,"D")
*
      YP.TODAY = YPROC.DATE
      YP.TODAY = ICONV((YP.TODAY[7,2]:"/":YP.TODAY[5,2]:"/":YP.TODAY[1,4]),"DE")
      YP.TODAY = OCONV(YP.TODAY,"D")
*
*----

*---- Build up Heading line formats

*      YP.RHEAD1 = "           ":FMT(YP.COMPANY.NAME,"22L"):SPACE(6):FMT(YP.TITLE,"35L")
      YP.RHEAD1 = FMT(YP.COMPANY.NAME,"22L"):SPACE(4):FMT(YP.TITLE,"35L")
      YP.RHEAD1 := " AS AT ":YP.TODAY


      YP.RHEAD2 = "AREA NAME ":FMT(YP.UNIT.AREA,"35L"):SPACE(3)
      YP.RHEAD2 := "PRINTED AT ":YP.DATE

      YP.RHEAD3 = SPACE(6):"TO: ":FMT(YP.UNIT.NAME,"38L")
      YP.RHEAD3 := SPACE(20):"PAGE NO    "

      YP.RHEAD4 = SPACE(17):"Periode d'application ":YP.START.DATE:" - ":YP.END.DATE
*
      YP.CHEAD1 = "" ; YP.CHEAD2 = ""
      FOR Y.NARR.HEAD.NO = 1 TO 3
*
         IF Y1.REC<RE.SRH.NARR.HD.1,Y.NARR.HEAD.NO,LNGG> <> "" THEN
*           Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.1,Y.NARR.HEAD.NO,LNGG>,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.NARR.HEAD.NO>]
            Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.1,Y.NARR.HEAD.NO,LNGG>,"35L")
            YP.CHEAD1 := Y.NARR.HEAD.VAR
         END ELSE
*           Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.1,Y.NARR.HEAD.NO,1>,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.NARR.HEAD.NO>]
            Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.1,Y.NARR.HEAD.NO,1>,"35L")
            YP.CHEAD1 := Y.NARR.HEAD.VAR
         END
*
      NEXT Y.NARR.HEAD.NO
*
      FOR Y.NARR.HEAD.NO = 1 TO 3
*
         IF Y1.REC<RE.SRH.NARR.HD.2,Y.NARR.HEAD.NO,LNGG> <> "" THEN
*           Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.2,Y.NARR.HEAD.NO,LNGG>,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.NARR.HEAD.NO>]
            Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.2,Y.NARR.HEAD.NO,LNGG>,"35L")
            YP.CHEAD2 := Y.NARR.HEAD.VAR
         END ELSE
*           Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.2,Y.NARR.HEAD.NO,1>,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.NARR.HEAD.NO>]
            Y.NARR.HEAD.VAR = FMT(Y1.REC<RE.SRH.NARR.HD.2,Y.NARR.HEAD.NO,1>,"35L")
            YP.CHEAD2 := Y.NARR.HEAD.VAR
         END
*
      NEXT Y.NARR.HEAD.NO
*
      YP.CHEAD1 = YP.CHEAD1:SPACE(80 - LEN(YP.CHEAD1))
      YP.CHEAD1[60,18] = 'en milliers de fr.'
      RETURN
*
PROCESS.PARA:
*===========
*
      EXECUTE "SSELECT ":YF.RE.STAT.LINE.CONT:" WITH @ID LIKE '":Y.CASH.LIQ.RPT:"...'"
      IF @SYSTEM.RETURN.CODE < 0 THEN
         TEXT = "SELECT ON ":YF.RE.STAT.LINE.CONT:" FAILED"
         GOTO FATAL.ERROR:
      END
*
      LOOP
         READNEXT Y.SLC.ID ELSE NULL
      WHILE Y.SLC.ID
*
         YD.LINE = ""
*
         READ Y.SLC.REC FROM F.RE.SLC, Y.SLC.ID ELSE
            TEXT = "UNABLE TO READ STAT.LINE.CONT RECORD ":Y.SLC.ID
            GOTO FATAL.ERROR:
         END
*
         IF Y.SLC.REC<RE.SLC.TYPE> = "HEADING" THEN
            GOSUB PRINT.HEADING.LINE:
         END ELSE
*
            Y.NARR = Y.SLC.REC<RE.SLC.DESC,1,1>
            IF Y.NARR = "DEF" THEN NULL
            ELSE
               LOCATE Y.NARR IN Y.LINE.ARRAY<1> SETTING YPOS ELSE
                  YPOS = ""
               END
*
               IF YPOS = "" THEN
*
*  Treat as a heading line and print it.
*
                  GOSUB PRINT.HEADING.LINE:
               END ELSE
*
                  LOCATE Y.NARR IN Y.ARRAY.1<1,1> SETTING YPOS.1 ELSE
                     YPOS.1 = ""
                  END
*
                  IF YPOS.1 = "" THEN
*
                     GOSUB PRINT.TOTAL.LINE:
                  END ELSE
*
                     Y.PRINT.AMT = Y.ARRAY.AMT<1,YPOS.1>
                     GOSUB PRINT.DETAIL.LINE:
                  END
               END
            END
         END
*
      REPEAT
*
      RETURN
*
PRINT.HEADING.LINE:
*=================
*     Y.NO.OF.DESCS = COUNT(Y1.REC<RE.SRH.LINE.NARR.SIZE>,VM) + 1
*
      Y.FMT.NARR = ""
      FOR Y.DESC.NO = 1 TO 3
         IF Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,LNGG> <> "" THEN
            Y.DESC.LINE = Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,LNGG>
*           Y.DESC.LINE = FMT(Y.DESC.LINE,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.DESC.NO>]
            IF Y.DESC.LINE THEN
               Y.DESC.LINE = FMT(Y.DESC.LINE,(LEN(Y.DESC.LINE):"L"))
               Y.FMT.NARR := Y.DESC.LINE
            END
         END ELSE
            Y.DESC.LINE = Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,1>
*           Y.DESC.LINE = FMT(Y.DESC.LINE,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.DESC.NO>]
            IF Y.DESC.LINE THEN
               Y.DESC.LINE = FMT(Y.DESC.LINE,(LEN(Y.DESC.LINE):"L"))
               Y.FMT.NARR := Y.DESC.LINE
            END
         END
      NEXT Y.DESC.NO
*
      IF LEN(Y.FMT.NARR) > 60 THEN
         YCHECK.LINE.SPACING = 1
         YD.LINE = Y.FMT.NARR[1,60]
         YSAVE.AFTER = Y.SLC.REC<RE.SLC.SPACE.AFTER>
         Y.SLC.REC<RE.SLC.SPACE.AFTER> = ""
         GOSUB CHECK.PRINT.LINE:
         Y.SLC.REC<RE.SLC.SPACE.AFTER> = YSAVE.AFTER
         YCHECK.LINE.SPACING = ""
         YD.LINE = Y.FMT.NARR[61,(LEN(Y.FMT.NARR) - 60)]
         Y.SLC.REC<RE.SLC.SPACE.BEFORE> = ""
         GOSUB CHECK.PRINT.LINE:
      END ELSE
         YD.LINE = FMT(Y.FMT.NARR,"60L")
         YCHECK.LINE.SPACING = ""
         GOSUB CHECK.PRINT.LINE:
      END
*
      RETURN
*
PRINT.DETAIL.LINE:
*================
      LOCATE Y.NARR IN Y.PERCENTAGE.LINES<1> SETTING YPERCENT ELSE
         YPERCENT = ""
      END
*
      IF YPERCENT THEN
         Y.FACTOR = Y.PERCENTAGE.VALUES<YPERCENT>
         Y.FACTOR = Y.FACTOR / 100
      END ELSE
         Y.FACTOR = 1
      END
*
      Y.PRINT.AMT = Y.PRINT.AMT * Y.FACTOR
*
      Y.FMT.NARR = ""
      FOR Y.DESC.NO = 2 TO 3
         IF Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,LNGG> <> "" THEN
            Y.DESC.LINE = Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,LNGG>
*           Y.DESC.LINE = FMT(Y.DESC.LINE,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.DESC.NO>]
            IF Y.DESC.LINE THEN
               Y.DESC.LINE = FMT(Y.DESC.LINE,(LEN(Y.DESC.LINE):"L"))
               Y.FMT.NARR := Y.DESC.LINE
            END
         END ELSE
            Y.DESC.LINE = Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,1>
*           Y.DESC.LINE = FMT(Y.DESC.LINE,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.DESC.NO>]
            IF Y.DESC.LINE THEN
               Y.DESC.LINE = FMT(Y.DESC.LINE,(LEN(Y.DESC.LINE):"L"))
               Y.FMT.NARR := Y.DESC.LINE
            END
         END
      NEXT Y.DESC.NO
      YD.AMT = Y.PRINT.AMT / 1000
      YD.AMT = OCONV(ICONV(YD.AMT,"MD0"),"MD0")
*
      LOCATE Y.NARR IN Y.OUT.LINES<1> SETTING YOUT.POS ELSE
         INS Y.NARR BEFORE Y.OUT.LINES<YOUT.POS>
         INS YD.AMT BEFORE Y.OUT.AMTS<YOUT.POS>
         YOUT.POS = ""
      END
*
      IF YOUT.POS THEN
         INS YD.AMT BEFORE Y.OUT.AMTS<YOUT.POS>
      END
*
      YD.AMT = FMT(YD.AMT,"13R")
      IF LEN(Y.FMT.NARR) > 60 THEN
         YD.LINE = Y.FMT.NARR[1,60]
         YCHECK.LINE.SPACING = 1
         YSAVE.AFTER = Y.SLC.REC<RE.SLC.SPACE.AFTER>
         Y.SLC.REC<RE.SLC.SPACE.AFTER> = ""
         GOSUB CHECK.PRINT.LINE:
         Y.SLC.REC<RE.SLC.SPACE.AFTER> = YSAVE.AFTER
         YCHECK.LINE.SPACING = ""
         YD.LINE = ""
         Y.TEMP.NARR = FMT(Y.FMT.NARR[61,(LEN(Y.FMT.NARR) - 60)],"60L")
         YD.LINE = Y.TEMP.NARR:SPACE(5):YD.AMT
         Y.SLC.REC<RE.SLC.SPACE.BEFORE> = ""
         GOSUB CHECK.PRINT.LINE:
      END ELSE
         YD.LINE = FMT(Y.FMT.NARR,"60L"):SPACE(5):YD.AMT
         YCHECK.LINE.SPACING = ""
         GOSUB CHECK.PRINT.LINE:
      END
      RETURN
*
PRINT.TOTAL.LINE:
*===============
      LOCATE Y.NARR IN Y.PERCENTAGE.LINES<1> SETTING YPERCENT ELSE
         YPERCENT = ""
      END
*
      IF YPERCENT THEN
         Y.FACTOR = Y.PERCENTAGE.VALUES<YPERCENT>
         Y.FACTOR = Y.FACTOR / 100
      END ELSE
         Y.FACTOR = 1
      END
*
      Y.PRINT.AMT = 0
      IF Y.NARR = "05" OR Y.NARR = "06" THEN
         FOR Y.I = 1 TO 4
            Y.J = "0":Y.I
            LOCATE Y.J IN Y.OUT.LINES<1> SETTING Y.TEMP ELSE Y.TEMP = ""
            IF Y.TEMP THEN Y.PRINT.AMT += Y.OUT.AMTS<Y.TEMP>
         NEXT Y.I
      END ELSE
         IF Y.NARR = "11" THEN
            FOR Y.I = 7 TO 10
               IF LEN(Y.I) = 1 THEN Y.J = "0":Y.I
                  ELSE Y.J = Y.I
               LOCATE Y.J IN Y.OUT.LINES<1> SETTING Y.TEMP ELSE Y.TEMP = ""
               IF Y.TEMP THEN Y.PRINT.AMT += Y.OUT.AMTS<Y.TEMP>
            NEXT Y.I
         END ELSE
            IF Y.NARR = "12" OR Y.NARR = "13" THEN
               LOCATE "11" IN Y.OUT.LINES<1> SETTING YTEMP.POS ELSE
                  YTEMP.POS = ""
               END
*
               Y11.AMT = Y.OUT.AMTS<YTEMP.POS>
               LOCATE "06" IN Y.OUT.LINES<1> SETTING YTEMP.POS ELSE
                  YTEMP.POS = ""
               END
*
               Y06.AMT = Y.OUT.AMTS<YTEMP.POS>
               Y.PRINT.AMT = Y11.AMT + Y06.AMT
               IF Y.PRINT.AMT > 0 THEN
                  IF Y.NARR = "13" THEN
                     Y.PRINT.AMT = 0
                  END
               END ELSE
                  IF Y.NARR = "12" THEN
                     Y.PRINT.AMT = 0
                  END
               END
*
            END
         END
      END
*
      Y.FMT.NARR = ""
      FOR Y.DESC.NO = 2 TO 3
         IF Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,LNGG> <> "" THEN
            Y.DESC.LINE = Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,LNGG>
*           Y.DESC.LINE = FMT(Y.DESC.LINE,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.DESC.NO>]
            IF Y.DESC.LINE THEN
               Y.DESC.LINE = FMT(Y.DESC.LINE,(LEN(Y.DESC.LINE):"L"))
               Y.FMT.NARR := Y.DESC.LINE
            END
         END ELSE
            Y.DESC.LINE = Y.SLC.REC<RE.SLC.DESC,Y.DESC.NO,1>
*           Y.DESC.LINE = FMT(Y.DESC.LINE,"35L")[1,Y1.REC<RE.SRH.LINE.NARR.SIZE,Y.DESC.NO>]
            IF Y.DESC.LINE THEN
               Y.DESC.LINE = FMT(Y.DESC.LINE,(LEN(Y.DESC.LINE):"L"))
               Y.FMT.NARR := Y.DESC.LINE
            END
         END
      NEXT Y.DESC.NO
*     YD.AMT = Y.PRINT.AMT / 1000
      YD.AMT = Y.PRINT.AMT * Y.FACTOR
      YD.AMT = OCONV(ICONV(YD.AMT,"MD0"),"MD0")
*
      LOCATE Y.NARR IN Y.OUT.LINES<1> SETTING YOUT.POS ELSE
         INS Y.NARR BEFORE Y.OUT.LINES<YOUT.POS>
         INS YD.AMT BEFORE Y.OUT.AMTS<YOUT.POS>
         YOUT.POS = ""
      END
*
      IF YOUT.POS THEN
         INS YD.AMT BEFORE Y.OUT.AMTS<YOUT.POS>
      END
      YD.AMT = FMT(YD.AMT,"13R")
*
      IF LEN(Y.FMT.NARR) > 60 THEN
         YD.LINE = Y.FMT.NARR[1,60]
         YCHECK.LINE.SPACING = 1
         YSAVE.AFTER = Y.SLC.REC<RE.SLC.SPACE.AFTER>
         Y.SLC.REC<RE.SLC.SPACE.AFTER> = ""
         GOSUB CHECK.PRINT.LINE:
         Y.SLC.REC<RE.SLC.SPACE.AFTER> = YSAVE.AFTER
         YCHECK.LINE.SPACING = ""
         YD.LINE = ""
         Y.TEMP.NARR = FMT(Y.FMT.NARR[61,(LEN(Y.FMT.NARR) - 60)],"60L")
         YD.LINE = Y.TEMP.NARR:SPACE(5):YD.AMT
         Y.SLC.REC<RE.SLC.SPACE.BEFORE> = ""
         GOSUB CHECK.PRINT.LINE:
      END ELSE
         YD.LINE = FMT(Y.FMT.NARR,"60L"):SPACE(5):YD.AMT
         YCHECK.LINE.SPACING = ""
         GOSUB CHECK.PRINT.LINE:
      END
      RETURN
*
CHECK.PRINT.LINE:
*===============
*
      Y.SPACE.BEFORE = Y.SLC.REC<RE.SLC.SPACE.BEFORE>
      IF Y.SPACE.BEFORE = "NEW" THEN
         Y.SPACE.BEFORE = YP.LINES.PER.PAGE
      END
      Y.SPACE.AFTER = Y.SLC.REC<RE.SLC.SPACE.AFTER>
      YCHECK.HEADER = YP.LINE.COUNT + Y.SPACE.BEFORE + 1
      IF YCHECK.HEADER GT YP.LINES.PER.PAGE THEN
         GOSUB PRINT.REPORT.HEADER:
         Y.SPACE.BEFORE = 0
      END
*
      FOR Y.I = 1 TO Y.SPACE.BEFORE
         PRINT ON YPRT.UNIT
      NEXT Y.I
*
      PRINT ON YPRT.UNIT YD.LINE
*
      YP.LINE.COUNT += Y.SPACE.BEFORE + 1
*
      IF Y.SPACE.AFTER THEN
         IF Y.SPACE.AFTER <> "NEW" THEN
            IF ( YP.LINE.COUNT + Y.SPACE.AFTER ) < YP.LINES.PER.PAGE THEN
               FOR Y.I = 1 TO Y.SPACE.AFTER
                  PRINT ON YPRT.UNIT
               NEXT Y.I
            END
            YP.LINE.COUNT += Y.SPACE.AFTER
         END ELSE
            YP.LINE.COUNT += YP.LINES.PER.PAGE
         END
      END
      RETURN
*
PRINT.REPORT.HEADER:
*===================
* Print report heading after incrementing page number
*
      YP.PAGE.COUNT += 1
*
      YP.LINE.COUNT = 9
      YP.RHEAD3[78,2] = FMT(YP.PAGE.COUNT,"2RZ")
      HEADING ON YPRT.UNIT YP.RHEAD1
      PRINT ON YPRT.UNIT YP.RHEAD2
      PRINT ON YPRT.UNIT YP.RHEAD3
      PRINT ON YPRT.UNIT YP.RHEAD4
      PRINT ON YPRT.UNIT
      PRINT ON YPRT.UNIT YP.CHEAD1
      IF YP.CHEAD2 <> "" THEN PRINT ON YPRT.UNIT YP.CHEAD2
         ELSE Y.LP.LINE.COUNT -= 1
      PRINT ON YPRT.UNIT
      RETURN
*
FATAL.ERROR:
*==========
      CALL FATAL.ERROR("RE.SBR.PRINT.CASH.LIQ")
*

   END
