* Version 15 16/05/01  GLOBUS Release No. 200508 29/07/05
*-----------------------------------------------------------------------------
* <Rating>9096</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE SC.SE.CALC.CH (MAT VALU)
*
*     Last updated by SECURITIES (ANDREAS) at 13:47:28 on 08/21/1986.
*
      DIM VALU(55)
      Z = 99                             ; * DEFAULT ATTRIBUTE
      CCY.MKT = 1                        ; * HARD CODE MARKET CURRENCY TO 1
*------------------------------------------------------------------------
*
* THIS PROGRAM CALCULATES THE FOLLOWING FIELDS -
*
*                 - Broker Commission
*                 - Stock Exchange Fees
*                 - Other Foreign Fees
*                 - Commission (Local Charges)
*
*------------------------------------------------------------------------
* 24/09/02 - EN_10001219
*            Conversion of error messages to error codes.
*------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.CURRENCY
$INSERT I_F.SECURITY.MASTER
$INSERT I_F.STK.EXC.CH
*------------------------------------------------------------------------
*
* EQUATE VARIABLES
*
*------------------------------------------------------------------------
*
* RECEIVED FIELDS
*
      EQUATE NOMINAL.NO TO VALU(1), VLUE.DATE TO VALU(2)
      EQUATE TRADE.DATE TO VALU(3), MATURITY.DATE TO VALU(4)
      EQUATE G.AMT.SEC.CCY TO VALU(5), G.AMT.TRADE.CCY TO VALU(6)
      EQUATE SECURITY.NO TO VALU(7), CCY.OF.SECURITY TO VALU(8)
      EQUATE CCY.OF.TRADE TO VALU(9), CUSTOMER.FLAG TO VALU(10)
      EQUATE TYPE.TYPE TO VALU(11),INTEREST.AMT TO VALU(12)
      EQUATE N.AMT.CCY.TRADE TO VALU(13),TRADE.PRICE TO VALU(14)
      EQUATE NET.TRADE TO VALU(15),TRANSACTION.TYPE TO VALU(16)
      EQUATE EXCHANGE.RATE TO VALU(17)
* TRANSACTION TYPE 1 = DEBIT , 2 = CREDIT
*
* TRANSMITTED FIELDS
*
      EQUATE BROKER.COMMISSION TO VALU(51)
      EQUATE STOCK.EXCHANGE.FEES TO VALU(52)
      EQUATE OTHER.FOREIGN.FEES TO VALU(53)
      EQUATE COMMISSION.LOCAL.CHARGES TO VALU(54)
*
      EQUATE BR.BRKG.CAT TO VALU(20)
      EQUATE BR.BRKG.DB.TR.CODE TO VALU(21)
      EQUATE BR.BRKG.CR.TR.CODE TO VALU(22)
      EQUATE BR.BRKG.AMT TO VALU(23)
*
      EQUATE CL.BRKG.CAT TO VALU(25)
      EQUATE CL.BRKG.DB.TR.CODE TO VALU(26)
      EQUATE CL.BRKG.CR.TR.CODE TO VALU(27)
      EQUATE CL.BRKG.AMT TO VALU(28)
*
      EQUATE BR.COMM.CAT TO VALU(30)
      EQUATE BR.COMM.DB.TR.CODE TO VALU(31)
      EQUATE BR.COMM.CR.TR.CODE TO VALU(32)
      EQUATE BR.COMM.AMT TO VALU(33)
*
      EQUATE CL.COMM.CAT TO VALU(35)
      EQUATE CL.COMM.DB.TR.CODE TO VALU(36)
      EQUATE CL.COMM.CR.TR.CODE TO VALU(37)
      EQUATE CL.COMM.AMT TO VALU(38)
*
      EQUATE BR.FOR.CAT TO VALU(40)
      EQUATE BR.FOR.DB.TR.CODE TO VALU(41)
      EQUATE BR.FOR.CR.TR.CODE TO VALU(42)
      EQUATE BR.FOR.AMT TO VALU(43)
*
      EQUATE CL.FOR.CAT TO VALU(45)
      EQUATE CL.FOR.DB.TR.CODE TO VALU(46)
      EQUATE CL.FOR.CR.TR.CODE TO VALU(47)
      EQUATE CL.FOR.AMT TO VALU(48)
*
      INTEREST.AMOUNT = VALU(12)
      SOFT.MESS = ''
      BROKER.COMM = 1
      SWISS.EXECUTED = LOCAL5<1,1>
      COUNTRY.CODE = LOCAL5<1,2>
      IF NET.TRADE[1,1] = 'Y' THEN CHARGE.INCLUDED = '' ELSE CHARGE.INCLUDED = LOCAL5<1,3>
*------------------------------------------------------------------------
*
* PRE-PROCESSING
*
*------------------------------------------------------------------------
*
* READ SECURITY RECORD
*
      SECTYP=""
      STK.EXC.F=""
      F.CCY = ""
      CALL OPF("F.CURRENCY",F.CCY)
      SECMASTER = ""
      CALL OPF ("F.SECURITY.MASTER",SECMASTER)
*      READ SM.REC FROM SECMASTER, SECURITY.NO ELSE
      SM.REC = '' ; ETEXT = ''
      CALL F.READ('F.SECURITY.MASTER',SECURITY.NO,SM.REC,SECMASTER,ETEXT)
      IF ETEXT THEN
         E = 'SC.RTN.REC.NOT.FOUND.ON.FILE.F.SECURITY.MASTER.2':FM:SECURITY.NO:VM:'F.SECURITY MASTER'
         GOTO BRK
      END
      BOND.OR.SHARE = SM.REC<SC.SCM.BOND.OR.SHARE>
      SEC.DOMICILE = SM.REC<SC.SCM.SECURITY.DOMICILE>
      NOTES = SM.REC<SC.SCM.NOTES>
      SCHULDS = SM.REC<SC.SCM.MUNICIPAL.GOVT>
      TRUST.CERTS = SM.REC<SC.SCM.UNIT.TRUST>
*
* READ STOCK EXCHANGE RECORD
*
      CALL OPF ("F.STK.EXC.CH",STK.EXC.F)
*      READ EX.REC FROM STK.EXC.F, "CH" ELSE
      EX.REC = '' ; ETEXT = ''
      CALL F.READ('F.STK.EXC.CH',"CH",EX.REC,STK.EXC.F,ETEXT)
      IF ETEXT THEN
         E = 'SC.RTN.REC.NOT.FOUND.FILE.F.STK.EXCH.CH':FM:'CH':VM:'F.STK.EXCH.CH'
         GOTO BRK
      END
*
      BROKER.COMMISSION = 0
      STOCK.EXCHANGE.FEES = 0
      OTHER.FOREIGN.FEES = 0
      COMMISSION.LOCAL.CHARGES = 0
*
      BR.BRKG.CAT = EX.REC<SC.ECH.BR.BROKRGE.CAT>
      BR.BRKG.DB.TR.CODE = EX.REC<SC.ECH.BR.DB.TRANS.CODE>
      BR.BRKG.CR.TR.CODE = EX.REC<SC.ECH.BR.CR.TRANS.CODE>
      BR.BRKG.AMT = 0
*
      CL.BRKG.CAT = EX.REC<Z>
      CL.BRKG.DB.TR.CODE = EX.REC<Z>
      CL.BRKG.CR.TR.CODE = EX.REC<Z>
      CL.BRKG.AMT = 0
*
      BR.COMM.CAT = EX.REC<Z>
      BR.COMM.DB.TR.CODE = EX.REC<Z>
      BR.COMM.CR.TR.CODE = EX.REC<Z>
      BR.COMM.AMT = 0
*
      CL.COMM.CAT = EX.REC<SC.ECH.CL.COMMISSN.CAT>
      CL.COMM.DB.TR.CODE = EX.REC<SC.ECH.CL.COM.DB.TRANS.CD>
      CL.COMM.CR.TR.CODE = EX.REC<SC.ECH.CL.COM.CR.TRANS.CD>
      CL.COMM.AMT = 0
*
      BR.FOR.CAT = EX.REC<Z>
      BR.FOR.DB.TR.CODE = EX.REC<Z>
      BR.FOR.CR.TR.CODE = EX.REC<Z>
      BR.FOR.AMT = 0
*
      CL.FOR.CAT = EX.REC<Z>
      CL.FOR.DB.TR.CODE = EX.REC<Z>
      CL.FOR.CR.TR.CODE = EX.REC<Z>
      CL.FOR.AMT = 0
*
      IF LOCAL6 THEN RETURN              ; * ONLY GET CATEGORIES AND DEBIT/CREDIT TRANS CODES
*
      GAMT=""
*      IF CCY.OF.SECURITY = EX.REC<SC.ECH.CURRENCY,1> THEN GAMT=G.AMT.SEC.CCY
      IF CCY.OF.TRADE = EX.REC<SC.ECH.CURRENCY,1> THEN GAMT=G.AMT.TRADE.CCY
*
* ADD UP ALL NOMINAL NO/AMOUNTS, CALCULATE INDIVIDUAL GROSS AMTS
*
      CCY.MKT = 1                        ; * HARD CODED CURRENCY MARKET TO 1
      NAMT = ""                          ; * RESET ARRAY OF TRADE PRICE GROSS AMOUNTS
      CONV.TP = ""                       ; * RESET TRADE PRICES ARRAY
      NOMS = ""                          ; * RESET NO. OF SHARES ARRAY
      GNAMT = 0                          ; * RESET GROSS NOMINAL AMOUNT TOTAL
      V$NUM = COUNT(NOMINAL.NO,SM) + 1   ; * COUNT NO OF TRADE PRICES
      FOR I = 1 TO V$NUM                 ; * FOR ALL TRADE PRICES
         CONV.TP = REPLACE(CONV.TP,1,I,0,TRADE.PRICE<1,1,I>)           ; * COPY TRADE PRICE
         NOMS = REPLACE(NOMS,1,I,0,NOMINAL.NO<1,1,I>)        ; * COPY NO. OF SHARES
         NAMT = REPLACE(NAMT,1,I,0,CONV.TP<1,I> * NOMS<1,I>)           ; * CALCULATE NOMINAL AMOUNT FOR A TRADE PRICE AND NO. OF SHARES
         IF GAMT = "" THEN
*
*** CONVERT NOMINAL GROSS (i,e NO. SHARES x TRADE PRICE)
*
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,NAMT<1,I>,EX.REC<SC.ECH.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            NAMT<1,I> = TMP
*
*** CONVERT TRADE PRICES TO NEW CURRENCY
*
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,CONV.TP<1,I>,EX.REC<SC.ECH.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            CONV.TP<1,I> = TMP
         END
*
***
*
         GNAMT = GNAMT + NAMT<1,I>       ; * ACCUMALATE GROSS NOMINAL AMOUNTS (CONVERTED)
      NEXT I
*
      IF GAMT = "" THEN
*
*** GROSS AMOUNTS NEED CONVERTING INTO COUNTRY'S CURRENCY
*
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE = "" ; TMP = ""
         CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,G.AMT.TRADE.CCY,EX.REC<SC.ECH.CURRENCY,1>,GAMT,D1,D2,D3,D4,RET.CODE)
         IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
         IF INTEREST.AMOUNT THEN
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE = "" ; TMP = ""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,INTEREST.AMOUNT,EX.REC<SC.ECH.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            INTEREST.AMOUNT = TMP
         END
      END
      GAIMT = GAMT
      IF BOND.OR.SHARE = 'B' THEN GAIMT += INTEREST.AMOUNT
      IF GAIMT < EX.REC<SC.ECH.MIN.TRANS.AMT> THEN
***         LOCAL4 = '1'
***         TEXT = 'MIN COMM IS TOTALLY NEGOTIABLE'
***         CALL REM
***         RETURN                         ;* PREMATURE END OF PROGRAM
      END
*------------------------------------------------------------------------
*
* CALCULATE CLIENT COMMISSION
*
*------------------------------------------------------------------------
      AMT = 0
*
* TEMP INITILISE
*
      IF CUSTOMER.FLAG = "C" OR CUSTOMER.FLAG = "B" THEN
         SECTION.1 = 0 ; SECTION.2 = 0
         SECTION.3 = 0 ; SECTION.4 = 0
         SECTION.5 = 0 ; SECTION.6 = 0
         BEGIN CASE
            CASE SWISS.EXECUTED
               GOSUB CALC.SWISS.AMT
            CASE OTHERWISE
               BEGIN CASE
                  CASE CHARGE.INCLUDED
                     GOSUB CALC.FOR.AMT
                     IF AMT = 0 THEN
                        FOREIGN.EXECUTED.WITHOUT = 1
                        GOSUB CALC.SWISS.AMT       ; * CALCULATE AMOUNT FOR TRANSACTION EXECUTED ABROAD I.E > 250,000
                     END
                  CASE OTHERWISE
                     GOSUB CALC.SWISS.AMT
               END CASE
         END CASE
*
         GOSUB CHECK.MIN.COMM
*
         CL.COMM.AMT = AMT
*
* CALCULATE BROKER COMMISSION IF REQUIRED
*
         IF CUSTOMER.FLAG = "B" THEN
            BEGIN CASE
               CASE BROKER.COMM
                  IF GAIMT <= 250000 THEN
                     BR.BRKG.AMT = CL.COMM.AMT / 2
                  END ELSE
                     BR.BRKG.AMT = (CL.COMM.AMT * 1) / 4
                  END
*                  IF BR.BRKG.AMT < MIN.AMT THEN BR.BRKG.AMT = MIN.AMT
               CASE OTHERWISE
                  BR.BRKG.AMT = 0
            END CASE
            CL.COMM.AMT = 0
         END
      END
*
      GOSUB CALC.CHRGS.COMMS
*
      IF SOFT.MESS THEN
***         TEXT = 'COMMISSION AMOUNT IS NEGOTIABLE'
***         CALL REM
      END
      RETURN                             ; * EXIT PROGRAM
*
*************************************
* SUBROUTINE TO CALCULATE THE AMOUNT
* FOR TRANSACTIONS IN SWITZERLAND .
*************************************
*-----------
CALC.SWISS.AMT:
*-----------

      BEGIN CASE
         CASE NOTES[1,1] = 'Y' OR SCHULDS[1,1] = 'Y'
            NUM1 = COUNT(EX.REC<SC.ECH.NOTES.SHDS.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.NOTES.SHDS.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.NOTES.SHDS.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.NOTES.SHDS.RATE,I>) / 100
                  IF I = NUM1 THEN
                     SOFT.MESS = 1
                  END ELSE I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.NOTES.SHDS.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.NOTES.SHDS.BAND,I> - V$VAR) * EX.REC<SC.ECH.NOTES.SHDS.RATE,I>) / 100
               END
            NEXT I
            SECTION.5 = 1
*            BROKER.COMM = 0
         CASE TRUST.CERTS = 'Y'
            NUM1 = COUNT(EX.REC<SC.ECH.TRST.CERTS.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.TRST.CERTS.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.TRST.CERTS.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.TRST.CERTS.RATE,I>) / 100
                  IF I = NUM1 THEN
                     SOFT.MESS = 1
                  END ELSE I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.TRST.CERTS.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.TRST.CERTS.BAND,I> - V$VAR) * EX.REC<SC.ECH.TRST.CERTS.RATE,I>) / 100
               END
            NEXT I
            SECTION.6 = 1
         CASE BOND.OR.SHARE = 'B' AND SEC.DOMICILE = 'CH'
            NUM1 = COUNT(EX.REC<SC.ECH.SWISS.BNDS.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.SWISS.BNDS.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.SWISS.BNDS.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.SWISS.BNDS.RATE,I>) / 100
                  IF I = NUM1 THEN
                     SOFT.MESS = 1
                  END ELSE I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.SWISS.BNDS.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.SWISS.BNDS.BAND,I> - V$VAR) * EX.REC<SC.ECH.SWISS.BNDS.RATE,I>) / 100
               END
            NEXT I
            SECTION.3 = 1
*            BROKER.COMM = 0
         CASE BOND.OR.SHARE = 'S' AND SEC.DOMICILE = 'CH'
            NUM1 = COUNT(EX.REC<SC.ECH.SWISS.SH.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT- EX.REC<SC.ECH.SWISS.SH.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.SWISS.SH.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.SWISS.SH.RATE,I>) / 100
                  IF I = NUM1 THEN
                     SOFT.MESS = 1
                  END ELSE I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.SWISS.SH.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.SWISS.SH.BAND,I> - V$VAR) * EX.REC<SC.ECH.SWISS.SH.RATE,I>) / 100
               END
            NEXT I
            SECTION.1 = 1
         CASE BOND.OR.SHARE = 'B'
            NUM1 = COUNT(EX.REC<SC.ECH.FRGN.BNDS.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.FRGN.BNDS.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.FRGN.BNDS.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.FRGN.BNDS.RATE,I>) / 100
                  IF I = NUM1 THEN
                     SOFT.MESS = 1
                  END ELSE I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.FRGN.BNDS.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.FRGN.BNDS.BAND,I> - V$VAR) * EX.REC<SC.ECH.FRGN.BNDS.RATE,I>) / 100
               END
            NEXT I
            SECTION.4 = 1
*            BROKER.COMM = 0
         CASE BOND.OR.SHARE = 'S'
            NUM1 = COUNT(EX.REC<SC.ECH.FRGN.SH.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.FRGN.SH.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.FRGN.SH.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.FRGN.SH.RATE,I>) / 100
                  IF I = NUM1 THEN
                     SOFT.MESS = 1
                  END ELSE I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.FRGN.SH.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.FRGN.SH.BAND,I> - V$VAR) * EX.REC<SC.ECH.FRGN.SH.RATE,I>) / 100
               END
            NEXT I
            SECTION.2 = 1
      END CASE
      RETURN
*
***********************************************
* SUBROUTINE TO CALCULATE THE AMOUNT FOR TRANS
* EXECUTED ABROAD.
***********************************************
*-------------
CALC.FOR.AMT:
*-------------

      BEGIN CASE
         CASE BOND.OR.SHARE = 'S'
            NUM1 = COUNT(EX.REC<SC.ECH.SHARES.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.SHARES.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.SHARES.BAND,I-1>
                  END
                  LOCATE COUNTRY.CODE IN EX.REC<SC.ECH.SHS.CNTRY.CD,I,1> SETTING POS ELSE POS = 0
                  IF NOT(POS) THEN
                     LOCATE 'OTHER' IN EX.REC<SC.ECH.SHS.CNTRY.CD,I,1> SETTING POS ELSE POS = 0
                  END
                  IF POS THEN
                     AMT = AMT +(TMP * EX.REC<SC.ECH.SHARES.RATE,I,POS>) / 100
                  END
                  I = NUM1
               END ELSE
                  LOCATE COUNTRY.CODE IN EX.REC<SC.ECH.SHS.CNTRY.CD,I,1> SETTING POS ELSE POS = 0
                  IF NOT(POS) THEN
                     LOCATE 'OTHER' IN EX.REC<SC.ECH.SHS.CNTRY.CD,I,1> SETTING POS ELSE POS = 0
                  END
                  IF POS THEN
                     IF I > 1 THEN V$VAR = EX.REC<SC.ECH.SHARES.BAND,I-1> ELSE V$VAR = 0
                     AMT = AMT +((EX.REC<SC.ECH.SHARES.BAND,I> - V$VAR) * EX.REC<SC.ECH.SHARES.RATE,I,POS>) / 100
                  END
               END
            NEXT I
         CASE BOND.OR.SHARE = 'B'
            NUM1 = COUNT(EX.REC<SC.ECH.BONDS.BAND>,VM) + 1
            FOR I=1 TO NUM1
               TMP.GAMT = GAIMT - EX.REC<SC.ECH.BONDS.BAND,I>
               IF TMP.GAMT LE 0 THEN
                  IF I = 1 THEN
                     TMP = GAIMT
                  END ELSE
                     TMP = GAIMT - EX.REC<SC.ECH.BONDS.BAND,I-1>
                  END
                  AMT = AMT + (TMP * EX.REC<SC.ECH.BONDS.RATE,I>) / 100
                  I = NUM1
               END ELSE
                  IF I > 1 THEN V$VAR = EX.REC<SC.ECH.BONDS.BAND,I-1> ELSE V$VAR = 0
                  AMT = AMT + ((EX.REC<SC.ECH.BONDS.BAND,I> - V$VAR) * EX.REC<SC.ECH.BONDS.RATE,I>) / 100
               END
            NEXT I
      END CASE
      IF TMP.GAMT > 0 THEN AMT = 0
      RETURN
*
**************************************************
* SUBROUTINE TO CHECK WHETHER MINIMUM COMMISSION
* IS TO BE APPLIED .
**************************************************
*---------------
CHECK.MIN.COMM:
*---------------

      BEGIN CASE
         CASE SWISS.EXECUTED
            BEGIN CASE
               CASE SECTION.1 OR SECTION.3 OR SECTION.2
                  MIN.AMT = EX.REC<SC.ECH.SWISS.MIN.COM.B.S>
                  IF AMT < EX.REC<SC.ECH.SWISS.MIN.COM.B.S> THEN
                     AMT = EX.REC<SC.ECH.SWISS.MIN.COM.B.S>
*                     IF SECTION.3 THEN BROKER.COMM = 0
                  END
               CASE SECTION.6
                  MIN.AMT = EX.REC<SC.ECH.SWISS.MIN.COM.TRST>
                  IF AMT < EX.REC<SC.ECH.SWISS.MIN.COM.TRST> THEN
                     AMT = EX.REC<SC.ECH.SWISS.MIN.COM.TRST>
                  END
            END CASE
         CASE OTHERWISE
            BEGIN CASE
               CASE SECTION.4 OR SECTION.5
                  MIN.AMT = EX.REC<SC.ECH.BNDS.FRGN.CCY.MIN>
                  IF AMT < EX.REC<SC.ECH.BNDS.FRGN.CCY.MIN> THEN
                     AMT = EX.REC<SC.ECH.BNDS.FRGN.CCY.MIN>
*                     BROKER.COMM = 0
                  END
               CASE OTHERWISE
                  MIN.AMT = EX.REC<SC.ECH.FRGN.MIN.COMM>
                  IF AMT < EX.REC<SC.ECH.FRGN.MIN.COMM> THEN
                     AMT = EX.REC<SC.ECH.FRGN.MIN.COMM>
*                     BROKER.COMM = 0
                  END
            END CASE
      END CASE
      RETURN
*
***********************************************************
* THIS SUBROUTINE WILL CALCULATE COMMISSIONS AND CHARGES
* FOR BOTH EITHER THE CUSTOMER OR THE BROKER .
***********************************************************
*-----------------
CALC.CHRGS.COMMS:
*-----------------
*------------------------------------------------------------------------
*
* CALCULATE - Broker Commission,Stock Exchange Fees,Other Foreign Fees,Commission (Local Charges)
*
*------------------------------------------------------------------------
      IF CUSTOMER.FLAG = "B" THEN
         BROKER.COMMISSION = BR.BRKG.AMT
      END
      IF CUSTOMER.FLAG = "C" THEN
         COMMISSION.LOCAL.CHARGES = CL.COMM.AMT
      END
      IF CCY.OF.TRADE <> EX.REC<SC.ECH.CURRENCY,1> THEN
*
*** CALCULATED VALUES NEED CONVERTING
*
         CCY.MKT=1
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF BROKER.COMMISSION THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ECH.CURRENCY,1>,BROKER.COMMISSION,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            BROKER.COMMISSION = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF STOCK.EXCHANGE.FEES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ECH.CURRENCY,1>,STOCK.EXCHANGE.FEES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            STOCK.EXCHANGE.FEES = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF OTHER.FOREIGN.FEES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ECH.CURRENCY,1>,OTHER.FOREIGN.FEES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            OTHER.FOREIGN.FEES = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF COMMISSION.LOCAL.CHARGES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ECH.CURRENCY,1>,COMMISSION.LOCAL.CHARGES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E=ETEXT ; GOTO BRK
            COMMISSION.LOCAL.CHARGES = TMP
         END
      END
*------------------------------------------------------------------------
*
*
      READV DP FROM F.CCY, CCY.OF.TRADE, EB.CUR.NO.OF.DECIMALS ELSE
         E = 'SC.RTN.REC.NOT.FOUND.FILE.F.CURRENCY':FM:'CHF':VM:'F.CURRENCY'
         GOTO BRK
      END
      BC = ICONV(BROKER.COMMISSION,"MD":DP)
      BROKER.COMMISSION = OCONV(BC,"MD":DP)
      STC = ICONV(STOCK.EXCHANGE.FEES,"MD":DP)
      STOCK.EXCHANGE.FEES = OCONV(STC,"MD":DP)
      OTF = ICONV(OTHER.FOREIGN.FEES,"MD":DP)
      OTHER.FOREIGN.FEES = OCONV(OTF,"MD":DP)
      CLC = ICONV(COMMISSION.LOCAL.CHARGES,"MD":DP)
      COMMISSION.LOCAL.CHARGES = OCONV(CLC,"MD":DP)
*
      RETURN
*
*----------*
* ERROR    *
*----------*
BRK:
      CALL ERR
      CALL PGM.BREAK
******************
* END OF CODING .
******************

   END
