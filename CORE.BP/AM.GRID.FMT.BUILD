* Version 1 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-183</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.GRID.FMT.BUILD(GRID.CODE,PRESELECT,DEPTH,TOTAL.VALUATION,YPERCENT)
*========================================================================
* Create records in AM.GRID.FMT file to display AM.GRID record in a query
* Build one record by line to display in query
* Format string to align data in cellular
* Recursive calling with a maximum depth
* in  : PRESELECT selection criteriy from the calling process
* in  : YPERCENT weight of the parent cellular (recursive call)
* in  : TOTAL.VALUATION portfolio valuation

*     Author : HAN
*     Date   : 01/06/2001
*========================================================================
*
* 28/02/2002 - GLOBUS_EN_10000479 - Main change for G12.2.00
*              Populate field SC.OPERATOR in AM.SCENARIO.
*              Populate fields LIM.EXP.DATE & NARRATIVE in SEC.OPEN.ORDER.
*              Correct bug fatal error if no SOO is created.
*
* 28/02/2002 - GLOBUS_EN_10000479 - Main change for G12.2.00
*              Get informations directly from the enquiry (column lenght...)
*              Used AM.GRID.FMT.PARAM record to format display
*
* 19/03/2002 - GLOBUS_BG_100000740 Calculation of Relative Weight
*              and Relative difference. SUB.ENQUIRY is now multivalued
*              in AM.GRID.FMT.PARAM
*
* 18/10/2002 - GE0200768 lost context after second level recursive call
*
* 18/10/2002 - GLOBUS_CI_10004209 lost context after second level recursive call
*
* 29/10/2002 - GLOBUS_BG_100002584 - Lost context during recursive call.
*
* 12/11/2002 - GLOBUS_BG_100002694 - Currency modelling.
*              Rebalance when total segment valuation is negative.
*
* 30/01/2003 - GLOBUS_EN_10001613 - Performance optimisation.
*
* 30/05/2003 - GLOBUS_BG_100004322 - SELECT WITH 4 dots
*
* 22/07/2004 - GLOBUS_CI_10021500
*              The field in AM.GRID.FMT does not get generated properly.
*              Convert the field, only if the FMT has been specified.
*
* 13/02/2007 - EN_10003191
*              DAS implementation
*
* 26/07/07 - CI_10050531
*            During compilation Variable OUTBOUND is never assigned warning.
*            Unassigned variable OUTBOUND is usewd instead of field name R.FMT<AM.FMT.OUTBOUND,COL>
*========================================================================
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.PARAMETER
$INSERT I_F.AM.GRID
$INSERT I_F.AM.GRID.FMT
$INSERT I_F.AM.GRID.FMT.PARAM
$INSERT I_F.ENQUIRY
* EN_10003191 - S
$INSERT I_DAS.COMMON
$INSERT I_DAS.AM.GRID.FMT
* EN_10003191 - E
*========================================================================

      GOSUB INITIALISE
*========================================================================
* Checking section
*========================================================================

* Do not execute if depth limit
      YDEPTH = DEPTH - 1
      IF YDEPTH < 0 THEN
         RETURN
      END

* Do not execute if grid record do not exist
      CALL F.READ(FN.AM.GRID,GRID.CODE,R.GRID,F.AM.GRID,ER)
      IF ER THEN
         RETURN
      END


*========================================================================
* Main controlling section
*========================================================================

      GOSUB DEL.OLD.GRID.FMT
      GOSUB READ.AM.PARAMETER
      GOSUB READ.AM.GRID.FMT
      GOSUB READ.ENQUIRY

* Calculate the lenght of a each column of the enquiry
      COL.LENGHT = ''
      I = 0
      LOOP
         I += 1
         FIELD.NAME = 'COL.':FMT(I,'R%2')
         FIND FIELD.NAME IN R.ENQUIRY<ENQ.FIELD.NAME> SETTING FMC,VMC ELSE
            EXIT
         END
         COL.LENGHT<I> = R.ENQUIRY<ENQ.LENGTH.MASK,VMC>[1,2]
      REPEAT

* Initialise a tab of record for each line in a row
      NB.LINES.BY.CELL = DCOUNT(R.FMT.PARAMETER<AM.GRPAR.DISP.LINE>,VM)
      DIM TAB.FMT(NB.LINES.BY.CELL) ; MAT TAB.FMT = ''

* Get grid data
      NB.ORD = DCOUNT(R.GRID<AM.GRD.ORD.MEMBER>,@VM)
      NB.ABC = DCOUNT(R.GRID<AM.GRD.ABC.MEMBER>,@VM)

      IF TOTAL.VALUATION = '' THEN
         TOTAL.VALUATION = R.GRID<AM.GRD.DATA.VALUE,NB.ABC,NB.ORD>
      END

      IF YPERCENT = '' THEN
         YPERCENT = 100
      END

* Begin format

* Contain the row number used in the key of the AM.GRID.FMT record "xxxxx.001"
      ROW.COUNTER = 0

      FOR ORD = 0 TO NB.ORD              ; * loop on ordonne (line). 0 is the title line

         R.FMT = ''
         MAT TAB.FMT = ''
         COL = 1
         GOSUB FORMAT.COLUMN

* write each line for a cell
         FOR I = 1 TO NB.LINES.BY.CELL
            R.FMT = TAB.FMT(I)
            IF R.FMT THEN
               R.FMT<AM.FMT.GRID.CODE> = GRID.CODE
               AM.GRID.FMT.CODE = GRID.CODE:".":FMT(ROW.COUNTER,"R%3")
               CALL F.WRITE(FN.AM.GRID.FMT,AM.GRID.FMT.CODE,R.FMT)
               ROW.COUNTER += 1
            END
         NEXT I

      NEXT ORD

      JOURNAL.BYPASS = ''
* CALL JOURNAL.UPDATE(AM.GRID.FMT.CODE)

      RETURN

*-------------
FORMAT.COLUMN:
*-------------

      FOR ABC = 0 TO NB.ABC           ; * loop on abcisse (column). 0 is the title column
         BEGIN CASE
            CASE (ORD EQ 0 AND ABC EQ 0)
               COL += 1
            CASE (ORD EQ 0 AND ABC NE 0)
               GOSUB SET.ABC.TITLE    ; * Set the abcisse title (column header)
               COL +=1
            CASE (ORD NE 0 AND ABC EQ 0)
               GOSUB SET.ORD.TITLE    ; * Set the ordonne title (first column of a line)
               COL +=1
            CASE (ORD NE 0 AND ABC NE 0)
               GOSUB SET.CELL         ; * Set the standard cell
               GOSUB ENRICH.DETAIL.CELL
               COL +=1
               IF R.GRID<AM.GRD.LINK,ABC,ORD> THEN
                  GRID.CODE.LINK = R.GRID<AM.GRD.LINK,ABC,ORD>
                  PRESELECT.LINK = YSELECT
                  YPERCENT.LINK = R.GRID<AM.GRD.MODEL.TARGET,ABC,ORD> * YPERCENT/100
                  CALL AM.GRID.FMT.BUILD(GRID.CODE.LINK,PRESELECT.LINK,YDEPTH,TOTAL.VALUATION,YPERCENT.LINK)
               END
         END CASE
         GOSUB SET.COORDONNES
      NEXT ABC
      RETURN
*
*========================================================================
* Subroutines
*========================================================================

*----------
INITIALISE:
*----------
      EQU TRUE TO 1, FALSE TO 0

      FN.AM.GRID = 'F.AM.GRID'
      F.AM.GRID = ''
      CALL OPF(FN.AM.GRID,F.AM.GRID)

      FN.AM.GRID.FMT = 'F.AM.GRID.FMT'
      F.AM.GRID.FMT = ''
      CALL OPF(FN.AM.GRID.FMT,F.AM.GRID.FMT)

      FN.AM.PARAMETER = 'F.AM.PARAMETER'
      F.AM.PARAMETER = ''
      CALL OPF(FN.AM.PARAMETER,F.AM.PARAMETER)

      FN.AM.GRID.FMT.PARAM = 'F.AM.GRID.FMT.PARAM'
      F.AM.GRID.FMT.PARAM = ''
      CALL OPF(FN.AM.GRID.FMT.PARAM,F.AM.GRID.FMT.PARAM)

      FN.ENQUIRY = 'F.ENQUIRY'
      F.ENQUIRY = ''
      CALL OPF(FN.ENQUIRY,F.ENQUIRY)
      RETURN

*----------------
DEL.OLD.GRID.FMT:
*----------------

* Delete old records for this portfolio or group "1.SAM.100053-1.AST-CCY...."
* EN_10003191 - S
      DAS.FILE.NAME = 'AM.GRID.FMT'
      DAS.ARGS =  GRID.CODE
      DAS.FILE.SUFFIX = ''
      DAS.LIST =  dasAmGridFmtIdMatchingPattern
      GOSUB DAS.INTERFACE
      SELECT.LIST = DAS.LIST
* EN_10003191 - E
      LOOP
         REMOVE CODE FROM SELECT.LIST SETTING MORE
      WHILE CODE DO
         CALL F.DELETE(FN.AM.GRID.FMT,CODE)
      REPEAT
      RETURN

*-----------------
READ.AM.PARAMETER:
*-----------------

* Get parameters from Company
      CALL CACHE.READ('F.AM.PARAMETER',ID.COMPANY,R.AM.PARAMETER,YERR)
*     CALL F.READ(FN.AM.PARAMETER,ID.COMPANY,R.AM.PARAMETER,F.AM.PARAMETER,ER)
      IF YERR THEN
         E = ER:' FILE ':FN.AM.PARAMETER:' ID ':ID.COMPANY
         GOSUB FATAL.ERROR
      END

      IF DEPTH = R.AM.PARAMETER<AM.PAR.RECUR.DEPTH> THEN
         ENQUIRY.NAME = R.AM.PARAMETER<AM.PAR.MAIN.ENQUIRY>
         AM.GRID.FMT.PARAM.CODE = R.AM.PARAMETER<AM.PAR.MAIN.DISP.FMT>
      END ELSE
* get only the first enquiry parameter
         ENQUIRY.NAME = R.AM.PARAMETER<AM.PAR.SUB.ENQUIRY,1>
         AM.GRID.FMT.PARAM.CODE = R.AM.PARAMETER<AM.PAR.SUB.DISP.FMT>
      END
      RETURN

*----------------
READ.AM.GRID.FMT:
*----------------

      CALL F.READ(FN.AM.GRID.FMT.PARAM,AM.GRID.FMT.PARAM.CODE,R.AM.GRID.FMT.PARAM,F.AM.GRID.FMT.PARAM,ER)
      R.FMT.PARAMETER = R.AM.GRID.FMT.PARAM
      IF ER THEN
         E = ER:' FILE ':FN.AM.GRID.FMT.PARAM:' ID ':AM.GRID.FMT.PARAM.CODE
         GOSUB FATAL.ERROR
      END
      RETURN

*------------
READ.ENQUIRY:
*------------

      CALL F.READ(FN.ENQUIRY,ENQUIRY.NAME,R.ENQUIRY,F.ENQUIRY,ER)
      IF ER THEN
         E = ER:' FILE ':FN.ENQUIRY:' ID ':ENQUIRY.NAME
         GOSUB FATAL.ERROR
      END
      RETURN

*--------------
SET.COORDONNES:
*--------------
      R.FMT = TAB.FMT(1)
      R.FMT<AM.FMT.ABC,ABC+1> = ABC
      R.FMT<AM.FMT.ORD,ABC+1> = ORD
      TAB.FMT(1) = R.FMT

      RETURN


*-------------
SET.ORD.TITLE:
*-------------
      R.FMT = TAB.FMT(1)
      YDT = R.GRID<AM.GRD.ORD.LABEL,ORD>
      YCELL = FMT(YDT,"L#":COL.LENGHT<COL>)
      R.FMT<AM.FMT.COL,COL> = YCELL
      TAB.FMT(1) = R.FMT

      RETURN


*-------------
SET.ABC.TITLE:
*-------------
      LINE.NO = 1
      I = 1
* LOOP WHILE ((I LE NB.LINES.BY.CELL) AND (R.FMT.PARAMETER<AM.GRPAR.DISP.LINE,I> = 'HEADER')) DO
      LOOP WHILE I LE NB.LINES.BY.CELL DO
         IF R.FMT.PARAMETER<AM.GRPAR.DISP.LINE,I> = 'HEADER' THEN
            R.FMT = TAB.FMT(LINE.NO)
            YCELL = ''
            NB.VALUES = DCOUNT(R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I>,SM)
            FOR J = 1 TO NB.VALUES
               YFMT = R.FMT.PARAMETER<AM.GRPAR.DISP.FORMAT,I,J>
               BEGIN CASE
                  CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'SEPARATOR'
                     YDT = R.FMT.PARAMETER<AM.GRPAR.DISP.CHAR,I,J>
                  CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'TITLE'
                     YDT = R.GRID<AM.GRD.ABC.LABEL,ABC>
                  CASE TRUE
                     YDT = ''
               END CASE
               YCELL := FMT(YDT,YFMT)
            NEXT J
            CONVERT @TM TO "" IN YCELL
            CELL.LENGHT = COL.LENGHT<COL>
       *    GOSUB CENTER.CELL
            R.FMT<AM.FMT.COL,COL> = YCELL
            TAB.FMT(LINE.NO) = R.FMT
            LINE.NO += 1
         END
         I += 1
      REPEAT

      RETURN


*--------
SET.CELL:
*--------

      LINE.NO = 1
      I = 1
* LOOP WHILE ((I LE NB.LINES.BY.CELL) AND (R.FMT.PARAMETER<AM.GRPAR.DISP.LINE,I> EQ 'DETAIL')) DO
      LOOP WHILE I LE NB.LINES.BY.CELL DO
         IF R.FMT.PARAMETER<AM.GRPAR.DISP.LINE,I> EQ 'DETAIL' THEN
            R.FMT = TAB.FMT(LINE.NO)
            YCELL = ''
            NB.VALUES = DCOUNT(R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I>,SM)
            FOR J = 1 TO NB.VALUES
               YFMT = R.FMT.PARAMETER<AM.GRPAR.DISP.FORMAT,I,J>
               GOSUB SET.CELL.DATA
               GOSUB CHECK.CELL.FMT
               YCELL := FIELD(YDT,'',1)
            NEXT J
            CONVERT @TM TO "" IN YCELL
            CELL.LENGHT = COL.LENGHT<COL>
        *   GOSUB CENTER.CELL
            R.FMT<AM.FMT.COL,COL> = YCELL
            IF R.FMT<AM.FMT.OUTBOUND,COL> = "YES" THEN   ;*CI_10050531 -S/E
               R.FMT<AM.FMT.COL,COL>:="#"
            END
            TAB.FMT(LINE.NO) = R.FMT
            LINE.NO += 1
         END
         I += 1
      REPEAT

      RETURN

*--------------
CHECK.CELL.FMT:
*--------------

      IF YFMT NE '' THEN   ; *CI_10021500 S/E
         YDT = FMT(YDT,YFMT)
         IF STATUS() # 0 THEN
            LINEX = STR('X',200)
            YDT = FMT(LINEX,YFMT)
         END
      END  ; *CI_10021500 S/E
      RETURN

*-------------
SET.CELL.DATA:
*-------------

      BEGIN CASE
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'SEPARATOR'
            YDT = R.FMT.PARAMETER<AM.GRPAR.DISP.CHAR,I,J>
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'TITLE'
            YDT = R.GRID<AM.GRD.ABC.LABEL,ABC>
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'ABSOLUTE.DIFFERENCE'
            GOSUB CALC.ABS.DIFF
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'ABSOLUTE.MODEL.MAX'
            YDT = R.GRID<AM.GRD.MODEL.MAX,ABC,ORD> * YPERCENT/100
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'ABSOLUTE.MODEL.MIN'
            YDT = R.GRID<AM.GRD.MODEL.MIN,ABC,ORD> * YPERCENT/100
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'ABSOLUTE.MODEL.TARGET'
            YDT = R.GRID<AM.GRD.MODEL.TARGET,ABC,ORD> * YPERCENT/100
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'ABSOLUTE.REAL.WEIGHT'
            GOSUB CALC.ABS.REAL.WGT
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'RELATIVE.DIFFERENCE'
            GOSUB CALC.REL.DIFF
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'VALUE'
            YDT = R.GRID<AM.GRD.DATA.VALUE,ABC,ORD>
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'RELATIVE.REAL.WEIGHT'
            GOSUB CALC.REL.REAL.WGT
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'RELATIVE.MODEL.MIN'
            YDT = R.GRID<AM.GRD.MODEL.MIN,ABC,ORD>
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'RELATIVE.MODEL.MAX'
            YDT = R.GRID<AM.GRD.MODEL.MAX,ABC,ORD>
         CASE R.FMT.PARAMETER<AM.GRPAR.DISP.VALUE,I,J> = 'RELATIVE.MODEL.TARGET'
            YDT = R.GRID<AM.GRD.MODEL.TARGET,ABC,ORD>
         CASE TRUE
            YDT = ''
      END CASE
      RETURN

*-----------------
CALC.REL.REAL.WGT:
*-----------------

      IF (YPERCENT # 0) AND (TOTAL.VALUATION # 0) THEN
         YDT = ((R.GRID<AM.GRD.DATA.VALUE,ABC,ORD> / TOTAL.VALUATION) / (YPERCENT/100)) * 100
      END ELSE
         YDT = 'X'
      END
      RETURN
*-----------------
CALC.ABS.REAL.WGT:
*-----------------

      IF TOTAL.VALUATION # 0 THEN
         YDT = R.GRID<AM.GRD.DATA.VALUE,ABC,ORD> / TOTAL.VALUATION * 100
      END ELSE
         YDT = 'X'
      END
      RETURN

*-------------
CALC.REL.DIFF:
*-------------

      IF (YPERCENT # 0) AND (TOTAL.VALUATION # 0) THEN
         YDT = (((R.GRID<AM.GRD.DATA.VALUE,ABC,ORD> / TOTAL.VALUATION) / (YPERCENT/100)) * 100) - R.GRID<AM.GRD.MODEL.TARGET,ABC,ORD>
      END ELSE
         YDT = 'X'
      END
      RETURN

*-------------
CALC.ABS.DIFF:
*-------------

      IF TOTAL.VALUATION # 0 THEN
         YDT = (R.GRID<AM.GRD.DATA.VALUE,ABC,ORD> / TOTAL.VALUATION) * 100 - R.GRID<AM.GRD.MODEL.TARGET,ABC,ORD> * YPERCENT/100
      END ELSE
         YDT = 'X'
      END
      RETURN

*------------------
ENRICH.DETAIL.CELL:
*------------------
      R.FMT = TAB.FMT(1)
      IF TOTAL.VALUATION # 0 THEN
         ABSOLUTE.REAL.WEIGHT = R.GRID<AM.GRD.DATA.VALUE,ABC,ORD> / TOTAL.VALUATION * 100
      END ELSE
         ABSOLUTE.REAL.WEIGHT = 0
      END
      ABSOLUTE.MODEL.MAX = R.GRID<AM.GRD.MODEL.MAX,ABC,ORD> * YPERCENT/100
      ABSOLUTE.MODEL.MIN = R.GRID<AM.GRD.MODEL.MIN,ABC,ORD> * YPERCENT/100
      R.FMT<AM.FMT.OUTBOUND,COL> = 'YES'
      IF ABSOLUTE.MODEL.MAX < ABSOLUTE.REAL.WEIGHT THEN
         R.FMT<AM.FMT.OUTBOUND,COL> = 'NO'
      END
      IF ABSOLUTE.MODEL.MIN > ABSOLUTE.REAL.WEIGHT THEN
         R.FMT<AM.FMT.OUTBOUND,COL> = 'NO'
      END

      R.FMT<AM.FMT.LINK,COL> = ''
      IF R.GRID<AM.GRD.LINK,ABC,ORD> THEN
         R.FMT<AM.FMT.LINK,COL> = R.GRID<AM.GRD.LINK,ABC,ORD>
      END

      R.FMT<AM.FMT.REFERENCE,COL> = ''
      IF R.GRID<AM.GRD.REFERENCE,ABC,ORD> THEN
         R.FMT<AM.FMT.REFERENCE,COL> = R.GRID<AM.GRD.REFERENCE,ABC,ORD>
         LIST.CODE = R.GRID<AM.GRD.CODE,ABC,ORD>
         CONVERT CHARX(251) TO ' ' IN LIST.CODE
         R.FMT<AM.FMT.CODE,COL> = LIST.CODE
      END

      YSELECT = PRESELECT
      IF ABC # NB.ABC THEN
         IF YSELECT # '' THEN
            YSELECT := '.'
         END
         YSELECT := R.GRID<AM.GRD.ABC.AXIS>:'.':R.GRID<AM.GRD.ABC.MEMBER,ABC>
      END
      IF ORD # NB.ORD THEN
         IF YSELECT # '' THEN
            YSELECT := '.'
         END
         YSELECT := R.GRID<AM.GRD.ORD.AXIS>:'.':R.GRID<AM.GRD.ORD.MEMBER,ORD>
      END
      R.FMT<AM.FMT.SELECT,COL> = YSELECT
      TAB.FMT(1) = R.FMT


      RETURN


*-----------
CENTER.CELL:
*-----------
* Append space before and after to center string in a standard cellular
* with a length of CELL.LENGHT
* Example:
* input: CELL.LENGHT = 14, YCELL = "AMERICA"
* output: YCELL = "    AMERICA   " -> 4space:string:3space

      WIDTH = LEN(YCELL)
      IF WIDTH > CELL.LENGHT THEN
         YCELL = YCELL[1,CELL.LENGHT]
      END ELSE
         IF WIDTH < CELL.LENGHT THEN
            ZONE = CELL.LENGHT - WIDTH
            ISODD = MOD(ZONE,2)
            IF ISODD THEN
               MD = ZONE / 2
               YCELL = SPACE(MD):YCELL:SPACE(MD+1)
            END ELSE
               MD = (ZONE) / 2
               YCELL = SPACE(MD):YCELL:SPACE(MD)
            END
         END
      END

      RETURN
* EN_10003191 - S
*---------------------------------------------------------------------------------------------
DAS.INTERFACE:
*-------------

      CALL DAS(DAS.FILE.NAME,DAS.LIST,DAS.ARGS,DAS.FILE.SUFFIX)

      RETURN
*---------------------------------------------------------------------------------------------
* EN_10003191 - E

*------------
FATAL.ERROR:
*------------
      TEXT = E
      CALL FATAL.ERROR('AM.GRID.FMT.BUILD')


   END
