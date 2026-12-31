* Version 5 15/05/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>175</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE RE.SBR.PRINT.GLOBAL.LIQ
*
*   Subroutine to print the Cash liquidity report ( SWISS NATIONAL
*   BANK REPORTING ) from RE.SBR.LIQUIDITY file.
*
$INSERT I_COMMON
$INSERT I_EQUATE
*
$INSERT I_F.COMPANY
$INSERT I_F.DATES
$INSERT I_F.RE.STAT.REPORT.HEAD
$INSERT I_F.RE.STAT.LINE.CONT
$INSERT I_F.RE.SBR.LIQUIDITY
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
      Y.GLOBAL.LIQ.RPT = Y.SBPARAMS<RE.SBP.GLOB.LIQ.REPORT>
      GOSUB SET.UP.HEADINGS:
*
      Y.PERCENTAGE.LINES = "18":FM:"19":FM:"21"
      Y.PERCENTAGE.VALUES = Y.SBPARAMS<RE.SBP.GLOB.PRCNTGS>
      CONVERT VM TO FM IN Y.PERCENTAGE.VALUES
      Y.OUT.LINES = ""
      Y.OUT.AMTS = ""
      Y.SPL.PROCESS.LINES = "05":FM:"12":FM:"14":FM:"15"
      Y.SPL.PROCESS.LINES := FM:"16":FM:"17":FM:"20":FM:"21":FM:"30":FM:"31"
      Y.SPL.PROCESS.LINES := FM:"33":FM:"34":FM:"35"
      Y.ADD.LINES = ""
      Y.ADD.LINES<1> = "01":VM:"02":VM:"03":VM:"04"
      Y.ADD.LINES<2> = "06":VM:"07":VM:"08":VM:"09":VM:"10":VM:"11"
      Y.ADD.LINES<3> = "12":VM:"13"
      Y.ADD.LINES<4> = "14":VM:"05"
      Y.ADD.LINES<5> = "05":VM:"14"
      Y.ADD.LINES<6> = "15"
      Y.ADD.LINES<7> = "17":VM:"18":VM:"19"
      Y.ADD.LINES<8> = "20"
      Y.ADD.LINES<9> = "16"
      Y.ADD.LINES<10> = "22":VM:"23":VM:"24":VM:"25":VM:"26":VM:"27"
      Y.ADD.LINES<10> = Y.ADD.LINES<10>:VM:"28":VM:"29":VM:"30"
      Y.ADD.LINES<11> = "31":VM:"32"
      Y.ADD.LINES<12> = "33":VM:"21"
      Y.ADD.LINES<13> = "33":VM:"21"
*
      Y.POS.NEG = ""
      Y.POS.NEG<4> = "POS"
      Y.POS.NEG<5> = "NEG"
      Y.POS.NEG<12> = "POS"
      Y.POS.NEG<13> = "NEG"
*
      Y.RPT.ID = "SBR.GLOBAL.LIQ"
      YPRT.UNIT = 2
      CALL PRINTER.ON(Y.RPT.ID,YPRT.UNIT)
*
      RETURN
*
OPEN.FILES:
*=========
*
      F.RPT.WRK.FILE = ""
      CALL OPF("F.SBR.GLOB.RPT.FILE",F.RPT.WRK.FILE)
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
      Y.REPORT = Y.GLOBAL.LIQ.RPT
      Y1.FILE = "F.RE.STAT.REPORT.HEAD" ; F.RE.STAT.REPORT.HEAD = ""
      Y.FILE.INP = Y1.FILE
      CALL OPF(Y.FILE.INP,F.RE.STAT.REPORT.HEAD)
      Y1.FILE = Y.FILE.INP<1>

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
*
      IF MOD(YEND.MM,3) THEN
         YEND.MM = INT(YEND.MM / 3) * 3
         IF YEND.MM = 0 THEN
            YEND.MM = 12
            YEND.YY = YEND.YY - 1
         END
      END
*
      YEND.MM = STR('0',(2-LEN(YEND.MM))):YEND.MM
*
      YEND.PRD.DATE = YEND.YY:YEND.MM:YEND.DD
      YSTART.PRD.DATE = YEND.PRD.DATE
      CALL CDT('',YSTART.PRD.DATE,'-93C')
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
      YP.CHEAD1 = YP.CHEAD1:SPACE(80 - LEN(YP.CHEAD1))
      YP.CHEAD1[60,18] = 'en milliers de fr.'
      RETURN
*
PROCESS.PARA:
*===========
*
      EXECUTE "SSELECT ":YF.RE.STAT.LINE.CONT:" WITH @ID LIKE '":Y.GLOBAL.LIQ.RPT:"...'"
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
               IF Y.NARR < 01 OR Y.NARR > 35 THEN
*
*  Treat as a heading line and print it.
*
                  GOSUB PRINT.HEADING.LINE:
               END ELSE
*
                  LOCATE Y.NARR IN Y.SPL.PROCESS.LINES<1> SETTING YPOS.1 ELSE
                     YPOS.1 = ""
                  END
*
                  IF YPOS.1 THEN
*
                     GOSUB PRINT.TOTAL.LINE:
                  END ELSE
*
                     Y.FILE.ID = "GL.":Y.NARR
                     READ Y.GLOBAL.LIQ.REC FROM F.RPT.WRK.FILE, Y.FILE.ID ELSE
                        Y.GLOBAL.LIQ.REC = ""
                     END
                     Y.PRINT.AMT = Y.GLOBAL.LIQ.REC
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
*
      GOSUB CALC.TOTAL.AMOUNTS:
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
CALC.TOTAL.AMOUNTS:
*=================
*
      LOCATE Y.NARR IN Y.SPL.PROCESS.LINES<1> SETTING Y.TOT.POS ELSE
         RETURN
      END
*
      Y.COMP.LINES = Y.ADD.LINES<Y.TOT.POS>
      LOOP
         REMOVE Y.CURR.LN FROM Y.COMP.LINES SETTING Y.INDEX.2
      WHILE Y.CURR.LN
*
         LOCATE Y.CURR.LN IN Y.OUT.LINES<1> SETTING Y.LN.POS ELSE
            Y.LN.POS = ""
         END
*
         IF Y.LN.POS THEN
            Y.PRINT.AMT += Y.OUT.AMTS<Y.LN.POS>
         END
*
      REPEAT
*
      IF Y.POS.NEG<Y.TOT.POS> <> "" THEN
         IF Y.POS.NEG<Y.TOT.POS> = "POS" THEN
            IF Y.PRINT.AMT < 0 THEN
               Y.PRINT.AMT = 0
            END
         END ELSE
            IF Y.PRINT.AMT > 0 THEN
               Y.PRINT.AMT = 0
            END
         END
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
      CALL FATAL.ERROR("RE.SBR.PRINT.GLOBAL.LIQ")
*

   END
