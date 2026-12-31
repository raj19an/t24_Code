* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-258</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.CCY.GRID.BUILD(RETURN.ARRAY)
*-----------------------------------------------------------------------------
* Program Description
*-----------------------------------------------------------------------------
* Modification History :
*
* 10/04/06 - BG_100010904
*            Removed file open for AM.VAL.PARAMETER as not used.
*
* 26/09/06 - BG_100011859
*            VALUATION.CCY parameter in AMFE framework is not activating
*
* 28/09/06 - BG_100012139
*            Enquiry GB.AM.CCY.GRID only showing data after online build.
*
* 12/02/07 - CI_10003191
*            DAS implementation
* 20/08/07 - CI_10003478
*            Segmentation Into Valution
*
* 27/09/11 - RTC 283361
*            Removing the line break characrer.
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.AM.VAL.EXTRACT.WRK
$INSERT I_F.SC.VALUATION.EXTRACT
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_F.SUB.ASSET.TYPE
$INSERT I_F.ASSET.TYPE
$INSERT I_BROWSER.TAGS
* EN_10003191 - S
$INSERT I_DAS.COMMON
$INSERT I_DAS.AM.VAL.EXTRACT.WRK
* EN_10003191 - E
*-----------------------------------------------------------------------------


*** <region name= debugInformation>
*** <desc>Information to help with debugging.</desc>
      xx = CURRENT.DATA
      yy = TOTAL.DATA
      zz = HEADER
      aa = EXTRACT.DATA

      bb = FORMATTED.DATA
      cc = PAGE.FIELDS
      dd = TOTAL.FIELDS
      ee = LABEL.FIELD
      ff = R.ENQ ; **
      gg = OPERAND.LIST
      ii = R.RECORD
      jj = ID
      kk = O.DATA
      ll = RANGE.AND.VALUE
      mm = D.FIELDS ; **
      nn = D.RANGE.AND.VALUE ; **
      oo = HEADER.HARDCOPY
      pp = STATUS.LINE
      qq = STATIC.HEADER
      rr = STATIC.HEADER.DATA
      ss = CURRENT.SELECTION
*** </region>

      GOSUB INITIALISE

      IF CONTINUE.TO.PROCESS THEN
         CALL AM.BUILD.VEX.WRK(D.FIELDS,D.RANGE.AND.VALUE,UNIQUE.PART,"","")
      END
* Process the valuation detaisl to build the ccy grid
      IF CONTINUE.TO.PROCESS THEN
         GOSUB PROCESS.VALUATION
      END
* Build the header rows of CCY's
      IF CONTINUE.TO.PROCESS THEN
         GOSUB BUILD.HEADER
      END
* Calculate all of the totals for the ccy grid
      IF CONTINUE.TO.PROCESS THEN
         GOSUB PROCESS.TOTALS
      END
* Populate first and last rows of data
      INS FIRST.ROW BEFORE MASTER.ARRAY<1>
      MASTER.ARRAY<-1> = LAST.ROW
      IF CONTINUE.TO.PROCESS THEN
         GOSUB PROCESS.FORMATTING
      END
* FORMAT VM into something useful for the enquiry
      CHANGE @VM TO "%" IN MASTER.ARRAY
      RETURN.ARRAY = MASTER.ARRAY

*** <region name= storeDebug>
*** <desc>storeDebugInformation</desc>
*OPEN "MWT.DATA" TO F.MWT.DATA THEN
*WRITE RETURN.ARRAY ON F.MWT.DATA,"MA"
*WRITE FM.DBG ON F.MWT.DATA,"FM"
*END
*** </region>

      E = '' ; * BG_100012139 S/E

      RETURN

*-----------------------------------------------------------------------------
*** <region name= INITIALISE>
*** <desc>Opens Files and initialses the routine.</desc>
INITIALISE:

      FN.AM.VAL.EXTRACT.WRK = 'F.AM.VAL.EXTRACT.WRK'
      F.AM.VAL.EXTRACT.WRK = ''
      CALL OPF(FN.AM.VAL.EXTRACT.WRK,F.AM.VAL.EXTRACT.WRK)

      FN.AM.VAL.EXTRACT.CTRL = 'F.AM.VAL.EXTRACT.CTRL'
      F.AM.VAL.EXTRACT.CTRL = ''
      CALL OPF(FN.AM.VAL.EXTRACT.CTRL,F.AM.VAL.EXTRACT.CTRL)

* BG_100010904 S/E - Lines removed.

      FN.SEC.ACC.MASTER = 'F.SEC.ACC.MASTER'
      F.SEC.ACC.MASTER = ''
      CALL OPF(FN.SEC.ACC.MASTER,F.SEC.ACC.MASTER)

      FN.SUB.ASSET.TYPE = 'F.SUB.ASSET.TYPE'
      F.SUB.ASSET.TYPE = ''
      CALL OPF(FN.SUB.ASSET.TYPE,F.SUB.ASSET.TYPE)

      FN.ASSET.TYPE = 'F.ASSET.TYPE'
      F.ASSET.TYPE = ''
      CALL OPF(FN.ASSET.TYPE,F.ASSET.TYPE)

      CONTINUE.TO.PROCESS = @TRUE

      ID.SEC.ACC.MASTER = ""
      LOCATE "SAM.NO" IN D.FIELDS<1> SETTING SAM.POS ELSE
         ENQ.ERROR = "Field SAM.NO must be populated"
         CONTINUE.TO.PROCESS = @FALSE
      END

      ID.SEC.ACC.MASTER = D.RANGE.AND.VALUE<SAM.POS>
      IF ID.SEC.ACC.MASTER = "" THEN
         ENQ.ERROR = "You must enter a portfolio no."
         CONTINUE.TO.PROCESS = @FALSE
      END

      VALUATION.CCY = ""
      LOCATE "VALUATION.CCY" IN D.FIELDS<1> SETTING VAL.CCY.POS ELSE
      END
      VALUATION.CCY = D.RANGE.AND.VALUE<VAL.CCY.POS>

      GROUPING.LEVEL = ""
      LOCATE "SUB.ASSET.SA" IN D.FIELDS<1> SETTING FOUND.POS THEN
* Do Nothing
         SUB.ASSET.YNO = D.RANGE.AND.VALUE<FOUND.POS>
         BEGIN CASE
            CASE UPCASE(SUB.ASSET.YNO[1,1]) = "S"
               GROUPING.LEVEL = "S"
            CASE UPCASE(SUB.ASSET.YNO[1,1]) = "A"
               GROUPING.LEVEL = "A"
            CASE 1
* Do honthing
         END CASE
      END

      SUFFIX = "D"
      RETURN.ARRAY = ""
      MASTER.ARRAY = "" ; ASSET.ARRAY = "" ; CCY.ARRAY = ""

      MAX.CCYS = 15                 ; * Max CCY's this routine can handle
      CCY.START.POS = 10            ; * Where in the totals array the CCY's live
      TOTAL.POS = CCY.START.POS - 1 ; * This is where the totals column will live.

      FIRST.ROW = "" 
      LAST.ROW  = ""
      
      CALL AM.VAL.CCY.VALIDATE(ID.SEC.ACC.MASTER,VALUATION.CCY,REF.CCY,CONTINUE.TO.PROCESS)
      IF VALUATION.CCY # '' THEN
         REF.CCY = VALUATION.CCY
      END

* Check if open orders to be included
      openOrders = @FALSE
      LOCATE 'OPEN.ORDERS' IN D.FIELDS<1> SETTING FOUND.POS THEN
         IF UPCASE(D.RANGE.AND.VALUE<FOUND.POS>[1,1]) = 'Y' THEN
            openOrders = @TRUE
         END
      END

      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= BUILD.ARRAY>
*** <desc>Builds the output array</desc>
BUILD.ARRAY:

      R.AM.VAL.EXTRACT.WRK = ''
      YERR = ''
      CALL F.READ(FN.AM.VAL.EXTRACT.WRK,ID.AM.VAL.EXTRACT.WRK,R.AM.VAL.EXTRACT.WRK,F.AM.VAL.EXTRACT.WRK,YERR)

      ASSET.GROUP= ""

* Get the asset group
*      CALL E.AM.VALUATION.GROUP(ASSET.GROUP,ID.AM.VAL.EXTRACT.WRK,GROUPING.LEVEL)

* Get the label for it
      ASSET.NAME = ""
*      CALL E.AM.VALUATION.GROUP.NAME(ASSET.NAME,ASSET.GROUP,GROUPING.LEVEL)
      ASSET.GROUP = R.AM.VAL.EXTRACT.WRK<SC.VEX.GROUP.CODE>
      ASSET.NAME  = R.AM.VAL.EXTRACT.WRK<SC.VEX.GROUP.NAME>
      ASSET.CCY = R.AM.VAL.EXTRACT.WRK<SC.VEX.SECURITY.CCY>
      ASSET.AMT = R.AM.VAL.EXTRACT.WRK<SC.VEX.ESTIMATION>

      GOSUB BUILD.ARRAY.VAL.CCY.CONVERSION ; * Converts the asset amount from column ccy to valuation ccy only if the valuation ccy is specified.

      LOCATE ASSET.CCY IN CCY.ARRAY SETTING CCY.POS THEN
         CCY.ARRAY<CCY.POS> = ASSET.CCY
      END ELSE
         CCY.ARRAY<-1>= ASSET.CCY
         CCY.POS = DCOUNT(CCY.ARRAY,@AM)
      END

      LOCATE ASSET.GROUP IN ASSET.ARRAY SETTING ASSET.POS THEN
         MERGE.ROW = MASTER.ARRAY<ASSET.POS>
         GOSUB BUILD.LINE
         MASTER.ARRAY<ASSET.POS> = ARRAY.LINE
      END ELSE
         MERGE.ROW = ""
         GOSUB BUILD.LINE
         MASTER.ARRAY<-1> = ARRAY.LINE
         ASSET.ARRAY<-1> = ASSET.GROUP
      END

      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= BUILD.LINE>
*** <desc>Processes a line of the array for processing by BUILD.ARRAY</desc>
BUILD.LINE:

      ARRAY.LINE = MERGE.ROW
* ARRAY.LINE<CCY.START.POS+MAX.CCYS> = ""
      ARRAY.LINE<1,1> = ASSET.POS
      ARRAY.LINE<1,2> = CHECK.ID
      ARRAY.LINE<1,3> = ASSET.GROUP
      ARRAY.LINE<1,4> = ASSET.NAME

* The Total needs to be in REF.CCY not in the current CCY
      GOSUB BUILD.LINE.REF.CCU.CONV ; * Convert total amount from ASSET.CCY to REF.CCY

      TOTAL.ASSET.AMT = TO.AMT
      ARRAY.LINE<1,TOTAL.POS> += TOTAL.ASSET.AMT
      CCY.OFFSET = CCY.POS - 1
      ARRAY.LINE<1,CCY.START.POS+CCY.OFFSET> += ASSET.AMT
      ARRAY.LINE<1,30> = ""
      CHANGE @AM TO @VM IN ARRAY.LINE

      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= PROCESS.FORMATTING>
*** <desc>Applies the correct formatting to the output array.</desc>
PROCESS.FORMATTING:
      FM.DBG = ""
      FM.DBG<-1> = "**MASTER ARRAY** **MASTER ARRAY** **MASTER ARRAY**"
      FM.DBG<-1> = MASTER.ARRAY
      FM.DBG<-1> = "**MASTER ARRAY** **MASTER ARRAY** **MASTER ARRAY**"

* Refresh No. Of Rows
      NO.ROWS = DCOUNT(MASTER.ARRAY,@AM)
      FM.DBG<-1> = "NO.ROWS = ":NO.ROWS
* Process Rows
      FOR PRO.ROW = 1 TO NO.ROWS
         NO.COLUMNS = DCOUNT(MASTER.ARRAY<PRO.ROW>,@VM)
         FM.DBG<-1> = "NO.COLS = ":NO.COLUMNS
* Process Columns
         GOSUB PROCESS.COLUMNS
      NEXT PRO.ROW

      FM.DBG<-1> = "**MASTER ARRAY** **MASTER ARRAY** **MASTER ARRAY**"
      FM.DBG<-1> = MASTER.ARRAY
      FM.DBG<-1> = "**MASTER ARRAY** **MASTER ARRAY** **MASTER ARRAY**"

      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= PROCESS.COLUMNS>
*** <desc>Process Column Formatting</desc>
PROCESS.COLUMNS:
     FOR PRO.COL = 1 TO NO.COLUMNS
        FM.DBG<-1> = "POS = (":PRO.ROW:",":PRO.COL:")"
* If its not 1,1..
        IF PRO.ROW # 1 AND PRO.COL # 1 THEN
* If its empty or has numeric data
           FM.DBG<-1> = "VAL = (":PRO.ROW:",":PRO.COL:") = ":DQUOTE(MASTER.ARRAY<PRO.ROW,PRO.COL>)

           IF NUM(MASTER.ARRAY<PRO.ROW,PRO.COL>) OR MASTER.ARRAY<PRO.ROW,PRO.COL> = "" THEN
* If the column title is populated
              FM.DBG<-1> = "HEAD = (":1:",":PRO.COL:") = ":DQUOTE(MASTER.ARRAY<1,PRO.COL>)
              FM.DBG<-1> = "HEAD = (":PRO.ROW:",":1:") = ":DQUOTE(MASTER.ARRAY<PRO.ROW,1>)
              GOSUB PROCESS.COL.DATA
            END
         END
      NEXT PRO.COL
      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= PROCESS.COL.DATA>
*** <desc>Process Column Data Formatting</desc>
PROCESS.COL.DATA:
      IF MASTER.ARRAY<1,PRO.COL> # '' THEN
* Format the field to LCCY decimal places
          FORMAT.VALUE = MASTER.ARRAY<PRO.ROW,PRO.COL>
          FM.DBG<-1> = "FORMAT.VALUE = ":DQUOTE(FORMAT.VALUE)
          GOSUB FORMAT.IT
          FM.DBG<-1> = "RETURN.VALUE = ":DQUOTE(RETURN.VALUE)
          MASTER.ARRAY<PRO.ROW,PRO.COL> = RETURN.VALUE
      END
      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= FORMAT.IT>
*** <desc>Formats a CCY/AMT data item</desc>
FORMAT.IT:
      RETURN.VALUE = ""
      FORMAT.VALUE  += 0
      
      COMI = REF.CCY:FORMAT.VALUE
      FM.DBG<-1> = "COMI=":COMI
      NVAR = "0":LEN(FORMAT.VALUE)
      
      TVAR = "" ; TVAR<1> = "AMT"
      TVAR<2> = "-":VM:VM:"YES" ; TVAR<2,2> = "C"
      TVAR<4> = LCCY
      TVAR<2,6> = "YES"
      FM.DBG<-1> = "NVAR=":DQUOTE(NVAR)
      FM.DBG<-1> = "TVAR=":DQUOTE(TVAR)
      CALL IN2AMT(NVAR,TVAR)
      RETURN.VALUE = FIELD(V$DISPLAY,SPACE(1),2)
      FM.DBG<-1> = "COMI=":COMI
      FM.DBG<-1> = "V$DISPLAY=":DQUOTE(V$DISPLAY)
      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= PROCESS.TOTALS>
*** <desc>Processes the totals for the data set</desc>
PROCESS.TOTALS:

      LAST.ROW = ""

      NO.ROWS = DCOUNT(MASTER.ARRAY,@AM)
      LAST.ROW = NO.ROWS+1:VM:VM:VM:"Total"

      TOTAL.AMT = 0
      FOR PRO.COL = CCY.START.POS TO (CCY.START.POS+MAX.CCYS)
         ROW.TOTAL = ""
         FOR PRO.ROW = 1 TO NO.ROWS
            IF FIRST.ROW<1,PRO.COL> # "" THEN

               AMT.TO.TOTAL =  MASTER.ARRAY<PRO.ROW,PRO.COL>

               GOSUB PROCESS.TOTALS.REF.CCY.CONV ; * Converts the totalling amount to the reference currency. (In the case of a valuation ccy being specified this will already be ref ccy)

               LAST.ROW<1,PRO.COL> += MASTER.ARRAY<PRO.ROW,PRO.COL>
               TOTAL.AMT += AMT.TO.TOTAL
            END
         NEXT PRO.ROW
      NEXT PRO.COL
      LAST.ROW<1,TOTAL.POS> = TOTAL.AMT


      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= BUILD.HEADER>
*** <desc>Builds the header for the grid</desc>
BUILD.HEADER:
      FIRST.ROW = "0"
      FIRST.ROW<1,CCY.START.POS+MAX.CCYS>= ""
      FIRST.ROW<1,CCY.START.POS> = CHANGE(CCY.ARRAY,@AM,@VM)
      FIRST.ROW<1,TOTAL.POS> = "Total (":REF.CCY:")" 
      
      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= PROCESS.VALUATION>
*** <desc>Processes the valuation data to build the array with BUILD.ARRAY</desc>
PROCESS.VALUATION:

* EN_10003191 - S
      DAS.FILE.NAME = 'AM.VAL.EXTRACT.WRK'
      DAS.ARGS = ''
      DAS.FILE.SUFFIX = ''
      DAS.LIST =  dasAmValExtractWrkAllIdsByGroup
      GOSUB DAS.INTERFACE
      AM.VAL.EXTRACT.WRK.LIST = DAS.LIST
* EN_10003191 - E

      LOOP
         REMOVE ID.AM.VAL.EXTRACT.WRK FROM AM.VAL.EXTRACT.WRK.LIST SETTING AM.VAL.EXTRACT.WRK.MARK
      WHILE ID.AM.VAL.EXTRACT.WRK : AM.VAL.EXTRACT.WRK.MARK
         CHECK.ID = FIELD(ID.AM.VAL.EXTRACT.WRK,".",1)
         BEGIN CASE
            CASE ID.SEC.ACC.MASTER # CHECK.ID
            CASE FIELD(ID.AM.VAL.EXTRACT.WRK,"*",1)[1] # "D" AND NOT(openOrders)
            CASE FIELD(ID.AM.VAL.EXTRACT.WRK,"*",2) # UNIQUE.PART
            CASE 1
               GOSUB BUILD.ARRAY
         END CASE
      REPEAT
      RETURN


*** </region>
*-----------------------------------------------------------------------------
*** <region name= CCY.CONVERSION>
CCY.CONVERSION:
*** <desc>Exchange rate conversion (FROM.CCY/TO.CCY)</desc>
      O.CCY.BUY = TO.CCY
      O.CCY.SELL = FROM.CCY
      O.SELL.AMOUNT = FROM.AMT

      CCY.MKT = "1"
      CCY.BUY = TO.CCY
      BUY.AMT = ""
      CCY.SELL = FROM.CCY
      SELL.AMT = FROM.AMT+0
      BASE.CCY = ""
      EXCHANGE.RATE = ""
      DIFFERENCE =""
      LCY.AMT = ""
      RETURN.CODE = ""
      IF SELL.AMT = 0 THEN
         BUY.AMT = 0
      END ELSE
         CALL EXCHRATE(CCY.MKT,CCY.BUY,BUY.AMT,CCY.SELL,SELL.AMT,BASE.CCY,EXCHANGE.RATE,DIFFERENCE,LCY.AMT,RETURN.CODE)
         RETURN.CODE = RETURN.CODE<1>
         IF RETURN.CODE = 'ERR' OR ETEXT # '' OR E # '' THEN
            E = "DX.RTN.CANT.SET.EXCH.RATE":FM:O.CCY.BUY:VM:O.CCY.SELL:VM:O.SELL.AMOUNT
            CONTINUE.TO.PROCESS = @FALSE
         END
      END

      TO.AMT = BUY.AMT + 0

      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= BUILD.ARRAY.VAL.CCY.CONVERSION>
BUILD.ARRAY.VAL.CCY.CONVERSION:
*** <desc>Converts the asset amount from column ccy to valuation ccy only if the valuation ccy is specified.</desc>
      IF VALUATION.CCY # '' THEN
         IF ASSET.CCY # REF.CCY THEN
            FROM.CCY = ASSET.CCY
            FROM.AMT = ASSET.AMT
            TO.CCY   = VALUATION.CCY
            TO.AMT   = ""
            GOSUB CCY.CONVERSION
            ASSET.AMT = TO.AMT
         END
      END
      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= PROCESS.TOTALS.REF.CCY.CONV>
PROCESS.TOTALS.REF.CCY.CONV:
*** <desc>Converts the totalling amount to the reference currency. (In the case of a valuation ccy being specified this will already be ref ccy)</desc>
      IF VALUATION.CCY = "" THEN
* ONLY DO THIS CONVERSION IF THE GRID DATA IS IN RAW FORMAT
         IF REF.CCY # FIRST.ROW<1,PRO.COL> THEN
            TO.CCY = REF.CCY
            FROM.CCY = FIRST.ROW<1,PRO.COL>
            FROM.AMT = AMT.TO.TOTAL
            TO.AMT = ""
            GOSUB CCY.CONVERSION
            AMT.TO.TOTAL = TO.AMT
         END
      END
      RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= BUILD.LINE.REF.CCU.CONV>
BUILD.LINE.REF.CCU.CONV:
*** <desc>Convert total amount from ASSET.CCY to REF.CCY</desc>
      IF VALUATION.CCY = "" THEN
         FROM.CCY = ASSET.CCY
         TO.CCY   = REF.CCY
         FROM.AMT = ASSET.AMT
         TO.AMT   = ""
         GOSUB CCY.CONVERSION
      END ELSE
         TO.AMT = ASSET.AMT ; * This will already have been converted by the build engine.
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
*** </region>
*-----------------------------------------------------------------------------

