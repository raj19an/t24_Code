* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-141</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.SVG.SECTOR.BUILD(RETURN.ARRAY)
*-----------------------------------------------------------------------------
* Program Description
*-----------------------------------------------------------------------------
* Modification History :
*
* 10/04/06 - BG_100010904
*            Removed file open for AM.VAL.PARAMETER as not used.
*
* 11/04/06 - BG_100010919
*            Some of the functionality is missing. Revert back to original.
*
* 13/02/07 - EN_10003191
*            DAS implementation
* 
* 04/01/2010 - RTC 10819
*              The enquiry AM.VAL.MULTIPIE doesn't show the pending position details. 
* 
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.AM.VAL.EXTRACT.WRK
$INSERT I_F.SC.VALUATION.EXTRACT
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_F.SUB.ASSET.TYPE
$INSERT I_F.ASSET.TYPE
$INSERT I_GTS.COMMON  ;*BG_100010919 S/E
* EN_10003191 - S
$INSERT I_DAS.COMMON
$INSERT I_DAS.AM.VAL.EXTRACT.WRK
* EN_10003191 - E
*-----------------------------------------------------------------------------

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

      GOSUB INITIALISE

* Rebuild the data file if required
      CALL AM.BUILD.VEX.WRK(D.FIELDS,D.RANGE.AND.VALUE,UNIQUE.PART,"","")

* Process the valuation detailS to build the svg grid
      GOSUB PROCESS.VALUATION

      GOSUB SORT.VALUATION.ARRAY

      NO.ROWS = DCOUNT(VALUATION.ARRAY,@AM)

      LAST.ITEM = ""
      LEVEL.IDX.NO = ""
      LEVEL.IDX.NO = 1
      LEVEL.CONTROL = ""
      FOR LEVEL.IDX.NO = 1 TO 4
         LEVEL.CONTROL<LEVEL.IDX.NO> = ""
         GOSUB PROCESS.LEVEL
      NEXT LEVEL.IDX.NO
      
*Set custom style sheet
      OFS$STYLE.SHEET = "/transforms/enquiry/svgEnqResponse.xsl"   ;*BG_100010919 S/E

      RETURN

*-----------------------------------------------------------------------------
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

      ID.SEC.ACC.MASTER = ""
      LOCATE "SAM.NO" IN D.FIELDS<1> SETTING SAM.POS ELSE
         ENQ.ERROR = "Field SAM.NO must be populated"
      END

      ID.SEC.ACC.MASTER = D.RANGE.AND.VALUE<SAM.POS>
      IF ID.SEC.ACC.MASTER = "" THEN
         ENQ.ERROR = "You must enter a portfolio no."
      END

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
      VALUATION.ARRAY = "" ; ASSET.ARRAY = "" ; CCY.ARRAY = ""

      DIM PROCESS.ARRAYS(10) ; MAT PROCESS.ARRAYS = ""

      RETURN

*-----------------------------------------------------------------------------
*
BUILD.ARRAY:

      R.AM.VAL.EXTRACT.WRK = ''
      YERR = ''
      CALL F.READ(FN.AM.VAL.EXTRACT.WRK,ID.AM.VAL.EXTRACT.WRK,R.AM.VAL.EXTRACT.WRK,F.AM.VAL.EXTRACT.WRK,YERR)

      G.ASSET.GROUP= ""
      A.ASSET.GROUP= ""
      S.ASSET.GROUP= ""
      T.ASSET.GROUP= ""

* Get the asset group
      CALL E.AM.VALUATION.GROUP(G.ASSET.GROUP,ID.AM.VAL.EXTRACT.WRK,"G")
      CALL E.AM.VALUATION.GROUP(A.ASSET.GROUP,ID.AM.VAL.EXTRACT.WRK,"A")
      CALL E.AM.VALUATION.GROUP(S.ASSET.GROUP,ID.AM.VAL.EXTRACT.WRK,"S")
      T.ASSET.GROUP = FIELD(ID.AM.VAL.EXTRACT.WRK,"*",1)

* Get the label for it
      G.ASSET.NAME = ""
      A.ASSET.NAME = ""
      S.ASSET.NAME = ""
      T.ASSET.NAME = ""

      CALL E.AM.VALUATION.GROUP.NAME(G.ASSET.NAME,G.ASSET.GROUP,"G")
      CALL E.AM.VALUATION.GROUP.NAME(A.ASSET.NAME,A.ASSET.GROUP,"A")
      CALL E.AM.VALUATION.GROUP.NAME(S.ASSET.NAME,S.ASSET.GROUP,"S")
      CALL E.AM.VAL.DESIGNATION(T.ASSET.NAME,ID.AM.VAL.EXTRACT.WRK)

* Remove special display characters
      CHANGE "<CRLF>" TO "," IN T.ASSET.NAME
*
      ASSET.CCY = R.AM.VAL.EXTRACT.WRK<SC.VEX.SECURITY.CCY>
*      ASSET.AMT = R.AM.VAL.EXTRACT.WRK<SC.VEX.ESTIMATION>
ASSET.AMT = R.AM.VAL.EXTRACT.WRK<SC.VEX.VALUE.REF.CCY>
ASSET.ABS = ABS(ASSET.AMT)
      ASSET.LS  = "Long"
      IF ASSET.AMT < 0 THEN
          ASSET.LS = "Short"
      END

      IF VALUATION.ARRAY = "" THEN
         IFM = ""
      END ELSE
         IFM = FM
      END

      IF ASSET.AMT # 0 AND ASSET.AMT # '' THEN
         THIS.ONE = ""
         THIS.ONE<1> = G.ASSET.GROUP
         THIS.ONE<2> = A.ASSET.GROUP
         THIS.ONE<3> = S.ASSET.GROUP
         THIS.ONE<4> = T.ASSET.GROUP
         THIS.ONE<5> = G.ASSET.NAME
         THIS.ONE<6> = A.ASSET.NAME
         THIS.ONE<7> = S.ASSET.NAME
         THIS.ONE<8> = T.ASSET.NAME
         THIS.ONE<9> = ASSET.AMT
         THIS.ONE<10> = ASSET.CCY
         THIS.ONE<11> = ASSET.ABS
         THIS.ONE<12> = ASSET.LS
         VALUATION.ARRAY := IFM:LOWER(THIS.ONE)
* Calculate the total valuation figure. (May need CCY conversion to SAM Ref CCY
         TOT.VALUATION += ASSET.ABS
      END


      RETURN

FORMAT.IT:
      RETURN.VALUE = ""
      FORMAT.VALUE  += 0
      COMI = REF.CCY:FORMAT.VALUE
      NVAR = "0":LEN(FORMAT.VALUE )
      TVAR = "" ; TVAR<1> = "AMT"
      TVAR<2> = "-":VM:VM:"YES" ; TVAR<2,2> = "C"
      TVAR<4> = LCCY
      CALL IN2AMT(NVAR,TVAR)
      RETURN.VALUE = FIELD(V$DISPLAY,SPACE(1),2)
*
      RETURN

PROCESS.VALUATION:

* EN_10003191 - S
      AM.VAL.EXTRACT.WRK.LIST = ''
      TOT.VALUATION = 0
      DAS.FILE.NAME = 'AM.VAL.EXTRACT.WRK'
      DAS.ARGS =  ''
      DAS.FILE.SUFFIX = ''
      DAS.LIST =  dasAllIds
      GOSUB DAS.INTERFACE
      AM.VAL.EXTRACT.WRK.LIST = DAS.LIST
* EN_10003191 - E

      LOOP
         REMOVE ID.AM.VAL.EXTRACT.WRK FROM AM.VAL.EXTRACT.WRK.LIST SETTING AM.VAL.EXTRACT.WRK.MARK
      WHILE ID.AM.VAL.EXTRACT.WRK : AM.VAL.EXTRACT.WRK.MARK
         CHECK.ID = FIELD(ID.AM.VAL.EXTRACT.WRK,".",1)
         BEGIN CASE
            CASE ID.SEC.ACC.MASTER # CHECK.ID
            CASE FIELD(ID.AM.VAL.EXTRACT.WRK,"*",2) # UNIQUE.PART
            CASE 1
               GOSUB BUILD.ARRAY
         END CASE
      REPEAT
      RETURN





PROCESS.LEVEL:
      PR.ELEMENT = 1
      PR.FOUND = 2
      PR.AMT = 3
      PR.INDEX   = 4
      PR.EXT.INDEX  = 5
      PR.ABS  = 6
      PR.VALUE = 10
      PR.AMOUNT= 11
      PR.LABEL = 12
      PR.LAST  = 13
      PR.LEVEL = 14

      PROCESS.ARRAY = ""
      THIS.ELEMENT = ""
      UP.ELEMENT   = ""
      LAST.THIS.ELEMENT = ""
      LAST.UP.ELEMENT   = ""
      LAST.FOUND.POS    = ""
      UP.LEVEL.IDX.NO = LEVEL.IDX.NO - 1
      FOR THIS.POS = 1 TO NO.ROWS
         THIS.ELEMENT = VALUATION.ARRAY<THIS.POS,LEVEL.IDX.NO>
         UP.ELEMENT   = ""
         IF UP.LEVEL.IDX.NO > 0 THEN
            UP.ELEMENT = VALUATION.ARRAY<THIS.POS,UP.LEVEL.IDX.NO>
         END
         LOCATE THIS.ELEMENT IN LEVEL.CONTROL<LEVEL.IDX.NO,1> SETTING FOUND.POS THEN
         END
         PA.PREFIX = ""
         GOSUB GET.PREFIX
         LEVEL.CONTROL<LEVEL.IDX.NO,FOUND.POS> = THIS.ELEMENT
         PROCESS.ARRAY<FOUND.POS,PR.ELEMENT> = THIS.ELEMENT
         PROCESS.ARRAY<FOUND.POS,PR.FOUND> = FOUND.POS
         IF LAST.UP.ELEMENT # UP.ELEMENT THEN
            PROCESS.ARRAY<FOUND.POS,PR.INDEX> = 1
         END ELSE
            IF LAST.FOUND.POS = FOUND.POS THEN
* DO NOTHING
            END ELSE
               PREV.POS = FOUND.POS-1
               PROCESS.ARRAY<FOUND.POS,PR.INDEX> = PROCESS.ARRAY<PREV.POS,PR.INDEX> + 1
            END
         END
         PROCESS.ARRAY<FOUND.POS,PR.AMT> += VALUATION.ARRAY<THIS.POS,9> ; * Asset Amt
         PROCESS.ARRAY<FOUND.POS,PR.ABS> += VALUATION.ARRAY<THIS.POS,11> ; * Asset ABS Amt
         PROCESS.ARRAY<FOUND.POS,PR.EXT.INDEX> = PA.PREFIX:PROCESS.ARRAY<FOUND.POS,PR.INDEX>

GOSUB POPULATE.RETURN.DATA
         LAST.THIS.ELEMENT = THIS.ELEMENT
         LAST.UP.ELEMENT   = UP.ELEMENT
         LAST.FOUND.POS    = FOUND.POS
      NEXT THIS.POS

      FOR I = 1 TO DCOUNT(PROCESS.ARRAY,@AM)
         IFM = ""
         IF RETURN.ARRAY # '' THEN
             IFM = FM
         END
         RETURN.ARRAY := IFM:PROCESS.ARRAY<I,PR.VALUE>
         RETURN.ARRAY := "*":PROCESS.ARRAY<I,PR.ABS>
         RETURN.ARRAY := "*":PROCESS.ARRAY<I,PR.LABEL>
         RETURN.ARRAY := "*":PROCESS.ARRAY<I,PR.LAST>
         RETURN.ARRAY := "*":PROCESS.ARRAY<I,PR.LEVEL>
      NEXT I
      PROCESS.ARRAYS(LEVEL.IDX.NO) = PROCESS.ARRAY

      RETURN

SORT.VALUATION.ARRAY:

      T.VM = "VVMM"
      T.SM = "SSMM"
      CHANGE VM TO T.VM IN VALUATION.ARRAY
      CHANGE SM TO T.SM IN VALUATION.ARRAY

      VALUATION.ARRAY = SORT(VALUATION.ARRAY)

      CHANGE T.VM TO VM IN VALUATION.ARRAY
      CHANGE T.SM TO SM IN VALUATION.ARRAY

      RETURN


GET.PREFIX:
* Get the prefix for the level no information
* UP.ELEMENT
* UP.LEVEL.IDX.NO
* LEVEL.IDX.NO
* LEVEL.PREFIX IS RETURNED
* PROCESS.ARRAY
*
      PA.PREFIX = ""
      IF LEVEL.IDX.NO = 1 THEN
          RETURN
      END
      XXX = PROCESS.ARRAYS(LEVEL.IDX.NO)
      YYY = PROCESS.ARRAYS(UP.LEVEL.IDX.NO)
      NO.PA.ROWS = DCOUNT(YYY,@AM)
      FOR THIS.PA.ROW = 1 TO NO.PA.ROWS
         IF YYY<THIS.PA.ROW,1> = UP.ELEMENT THEN
            PA.PREFIX = YYY<THIS.PA.ROW,PR.EXT.INDEX>:"."
         END
      NEXT THIS.PA.ROW
      RETURN

POPULATE.RETURN.DATA:
      NAME.POS = 5 + (LEVEL.IDX.NO-1)

      TEMP.AMT = ABS(PROCESS.ARRAY<FOUND.POS,PR.ABS>)
      IF TOT.VALUATION = 0 THEN
         TEMP.VALUE = 0
      END ELSE
         TEMP.VALUE = TEMP.AMT / TOT.VALUATION
      END

      PROCESS.ARRAY<FOUND.POS,PR.VALUE> = TEMP.VALUE

      PROCESS.ARRAY<FOUND.POS,PR.AMOUNT> = PROCESS.ARRAY<FOUND.POS,PR.AMT>
      REF.CCY = LCCY
      FORMAT.VALUE = PROCESS.ARRAY<FOUND.POS,PR.AMT>
      GOSUB FORMAT.IT
      PROCESS.ARRAY<FOUND.POS,PR.LABEL>  = VALUATION.ARRAY<THIS.POS,NAME.POS> : " : " : RETURN.VALUE : " "
      IF THIS.POS = NO.ROWS AND LEVEL.IDX.NO = 4 THEN
         PROCESS.ARRAY<FOUND.POS,PR.LAST> = "true"
      END ELSE
         PROCESS.ARRAY<FOUND.POS,PR.LAST> = "false"
      END
      PROCESS.ARRAY<FOUND.POS,PR.LEVEL> = PROCESS.ARRAY<FOUND.POS,PR.EXT.INDEX>

      RETURN


* EN_10003191 - S
*---------------------------------------------------------------------------------------------
DAS.INTERFACE:
*-------------

      CALL DAS(DAS.FILE.NAME,DAS.LIST,DAS.ARGS,DAS.FILE.SUFFIX)

      RETURN
*---------------------------------------------------------------------------------------------
* EN_10003191 - E

END
