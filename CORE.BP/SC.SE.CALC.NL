* Version 6 16/05/01  GLOBUS Release No. 200508 29/07/05
*-----------------------------------------------------------------------------
* <Rating>3342</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE SC.SE.CALC.NL (MAT VALU)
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
$INSERT I_F.STK.EXC.NL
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
      EQUATE PRICE.TYPE TO VALU(11),INTEREST.AMT TO VALU(12)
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
      CALL OPF ("F.SECURITY.MASTER",SECTYP)
      F.CCY = ""
      CALL OPF("F.CURRENCY",F.CCY)
      READ ST.REC FROM SECTYP, VALU(7) ELSE
         E = 'SC.RTN.REC.NOT.FOUND.ON.FILE.F.SECURITY.MASTER.4':FM:VALU(7):'F.SECURITY.MASTER'
         GOTO BRK
      END
*
* READ STOCK EXCHANGE RECORD
*
      CALL OPF ("F.STK.EXC.NL",STK.EXC.F)
      READ EX.REC FROM STK.EXC.F, "NL" ELSE
         E = 'SC.RTN.REC.NOT.FOUND.FILE.F.STK.EXCH.NL':FM:'NL':VM:'F.STK.EXC.NL'
         GOTO BRK
      END
*
      BROKER.COMMISSION = 0
      STOCK.EXCHANGE.FEES = 0
      OTHER.FOREIGN.FEES = 0
      COMMISSION.LOCAL.CHARGES = 0
*
      BR.BRKG.CAT = EX.REC<SC.ENL.BR.BROKRGE.CAT>
      BR.BRKG.DB.TR.CODE = EX.REC<SC.ENL.BR.DB.TRANS.CODE>
      BR.BRKG.CR.TR.CODE = EX.REC<SC.ENL.BR.CR.TRANS.CODE>
      BR.BRKG.AMT = 0
*
      CL.BRKG.CAT = EX.REC<SC.ENL.CL.BROKRGE.CAT>
      CL.BRKG.DB.TR.CODE = EX.REC<SC.ENL.CL.DB.TRANS.CODE>
      CL.BRKG.CR.TR.CODE = EX.REC<SC.ENL.CL.CR.TRANS.CODE>
      CL.BRKG.AMT = 0
*
      BR.COMM.CAT = EX.REC<Z>
      BR.COMM.DB.TR.CODE = EX.REC<Z>
      BR.COMM.CR.TR.CODE = EX.REC<Z>
      BR.COMM.AMT = 0
*
      CL.COMM.CAT = EX.REC<SC.ENL.CL.COMMISSN.CAT>
      CL.COMM.DB.TR.CODE = EX.REC<SC.ENL.CL.COM.DB.TRANS.CD>
      CL.COMM.CR.TR.CODE = EX.REC<SC.ENL.CL.COM.CR.TRANS.CD>
      CL.COMM.AMT = 0
*
      BR.FOR.CAT = EX.REC<SC.ENL.BR.FOREIGN.CAT>
      BR.FOR.DB.TR.CODE = EX.REC<SC.ENL.BR.FOR.DB.TRANS.CD>
      BR.FOR.CR.TR.CODE = EX.REC<SC.ENL.BR.FOR.CR.TRANS.CD>
      BR.FOR.AMT = 0
*
      CL.FOR.CAT = EX.REC<SC.ENL.CL.FOREIGN.CAT>
      CL.FOR.DB.TR.CODE = EX.REC<SC.ENL.CL.FOR.DB.TRANS.CD>
      CL.FOR.CR.TR.CODE = EX.REC<SC.ENL.CL.FOR.CR.TRANS.CD>
      CL.FOR.AMT = 0
*
      IF LOCAL6 THEN RETURN              ; * ONLY GET CATEGORIES AND DEBIT/CREDIT TRANS CODES
*
      GAMT=""
*      IF CCY.OF.SECURITY = EX.REC<SC.ENL.CURRENCY,1> THEN GAMT=G.AMT.SEC.CCY
      IF CCY.OF.TRADE = EX.REC<SC.ENL.CURRENCY,1> THEN GAMT=G.AMT.TRADE.CCY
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
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,NAMT<1,I>,EX.REC<SC.ENL.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
            NAMT<1,I> = TMP
*
*** CONVERT TRADE PRICES TO NEW CURRENCY
*
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,CONV.TP<1,I>,EX.REC<SC.ENL.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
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
         CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,G.AMT.TRADE.CCY,EX.REC<SC.ENL.CURRENCY,1>,GAMT,D1,D2,D3,D4,RET.CODE)
         IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
         IF INTEREST.AMT THEN
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE = "" ; TMP = ""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,INTEREST.AMT,EX.REC<SC.ENL.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
            INTEREST.AMT = TMP
         END
      END
      GAIMT=GAMT+INTEREST.AMT
      IMATURITY.DATE=ICONV(MATURITY.DATE,"D") ; IVLUE.DATE=ICONV(VLUE.DATE,"D")
      DIFF.DAYS = ABS(IMATURITY.DATE - IVLUE.DATE)
*
*-----------------------------------------------------------------------
*
* CALCULATE BROKER BROKERAGE
*
*----------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "B" THEN
         IF ST.REC<SC.SCM.BOND.OR.SHARE> = "S" THEN
            V$NUM = COUNT(EX.REC<SC.ENL.BR.SH.SEC.LEVEL>,VM) + 1
            TMP = GAIMT
            FOR I = 1 TO V$NUM
               TMP = TMP - EX.REC<SC.ENL.BR.SH.SEC.LEVEL,I>
               IF TMP LE 0 THEN
                  TMP = TMP + EX.REC<SC.ENL.BR.SH.SEC.LEVEL,I>
                  AMT = AMT + (TMP * EX.REC<SC.ENL.BR.SH.SEC.RATE,I>) /100
                  GOTO EX1
               END
               AMT = AMT + (EX.REC<SC.ENL.BR.SH.SEC.LEVEL,I> * EX.REC<SC.ENL.BR.SH.SEC.RATE,I>) / 100
            NEXT I
         END ELSE
            V$NUM = COUNT(EX.REC<SC.ENL.BR.BD.SEC.LEVEL>,VM) + 1
            TMP = GAIMT
            FOR I = 1 TO V$NUM
               TMP = TMP - EX.REC<SC.ENL.BR.BD.SEC.LEVEL,I>
               IF TMP LE 0 THEN
                  TMP = TMP + EX.REC<SC.ENL.BR.BD.SEC.LEVEL,I>
                  AMT = AMT + (TMP * EX.REC<SC.ENL.BR.BD.SEC.RATE,I>) /100
                  GOTO EX1
               END
               AMT = AMT + (EX.REC<SC.ENL.BR.BD.SEC.LEVEL,I> * EX.REC<SC.ENL.BR.BD.SEC.RATE,I>) / 100
            NEXT I
         END
EX1:
         IF ST.REC<SC.SCM.RIGHTS.FLAG> <> "Y" AND AMT < EX.REC<SC.ENL.BR.NON.RI.SEC.MIN> THEN AMT = EX.REC<SC.ENL.BR.NON.RI.SEC.MIN>
         BR.BRKG.AMT = AMT
      END
*
*-----------------------------------------------------------------------
*
* CALCULATE CLIENT BROKERAGE
*
*----------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "C" THEN
         IF ST.REC<SC.SCM.BOND.OR.SHARE> = "S" THEN
            V$NUM = COUNT(EX.REC<SC.ENL.CL.BRKG.SH.LEV>,VM) + 1
            TMP = GAIMT
            FOR I = 1 TO V$NUM
               TMP = TMP - EX.REC<SC.ENL.CL.BRKG.SH.LEV,I>
               IF TMP LE 0 THEN
                  TMP = TMP + EX.REC<SC.ENL.CL.BRKG.SH.LEV,I>
                  AMT = AMT + (TMP * EX.REC<SC.ENL.CL.SH.BRKG.RATE,I>) /100
                  GOTO EX2
               END
               AMT = AMT + (EX.REC<SC.ENL.CL.BRKG.SH.LEV,I> * EX.REC<SC.ENL.CL.SH.BRKG.RATE,I>) / 100
            NEXT I
         END ELSE
            V$NUM = COUNT(EX.REC<SC.ENL.CL.BRKG.BD.LEV>,VM) + 1
            TMP = GAIMT
            FOR I = 1 TO V$NUM
               TMP = TMP - EX.REC<SC.ENL.CL.BRKG.BD.LEV,I>
               IF TMP LE 0 THEN
                  TMP = TMP + EX.REC<SC.ENL.CL.BRKG.BD.LEV,I>
                  AMT = AMT + (TMP * EX.REC<SC.ENL.CL.BD.BRKG.RATE,I>) /100
                  GOTO EX2
               END
               AMT = AMT + (EX.REC<SC.ENL.CL.BRKG.BD.LEV,I> * EX.REC<SC.ENL.CL.BD.BRKG.RATE,I>) / 100
            NEXT I
         END
EX2:
         IF ST.REC<SC.SCM.DEBENTURE> <> "Y" AND AMT < EX.REC<SC.ENL.CL.NON.RI.MIN.CHG> THEN AMT = EX.REC<SC.ENL.CL.NON.RI.MIN.CHG>
         CL.BRKG.AMT = AMT
      END
** AMT = AMT + FEE
*-----------------------------------------------------------------------
*
* CALCULATE BROKER COMMISSION
*
*----------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "B" THEN
         BR.COMM.AMT = AMT
      END
*------------------------------------------------------------------------
*
* CALCULATE CLIENT COMMISSION
*
*------------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "C" THEN
         AMT = (GAIMT * EX.REC<SC.ENL.CL.COM.PRCNTG.CHG>) / 100
         CL.COMM.AMT = AMT
      END
*------------------------------------------------------------------------
*
* CALCULATE BROKER FOREIGN CHARGES
*
*------------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "B" THEN
         IF ST.REC<SC.SCM.RIGHTS.FLAG> <> "Y" THEN AMT = EX.REC<SC.ENL.BR.NON.RI.FOR.CHG>
         BR.FOR.AMT = AMT
      END
*------------------------------------------------------------------------
*
* CALCULATE CLIENT FOREIGN CHARGES
*
*------------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "C" THEN
         IF ST.REC<SC.SCM.RIGHTS.FLAG> <> "Y" THEN AMT = EX.REC<SC.ENL.CL.NON.RI.FOR.CHG>
         CL.FOR.AMT = AMT
      END
*------------------------------------------------------------------------
*
* CALCULATE - Broker Commission,Stock Exchange Fees,Other Foreign Fees,Commission (Local Charges)
*
*------------------------------------------------------------------------
      IF CUSTOMER.FLAG = "B" THEN
         BROKER.COMMISSION = BR.BRKG.AMT
         STOCK.EXCHANGE.FEES = 0
         OTHER.FOREIGN.FEES = BR.FOR.AMT
         COMMISSION.LOCAL.CHARGES = 0
      END
      IF CUSTOMER.FLAG = "C" THEN
         BROKER.COMMISSION = CL.BRKG.AMT
         STOCK.EXCHANGE.FEES = 0
         OTHER.FOREIGN.FEES = CL.FOR.AMT
         COMMISSION.LOCAL.CHARGES = CL.COMM.AMT
      END
      IF CCY.OF.TRADE <> EX.REC<SC.ENL.CURRENCY,1> THEN
*
*** CALCULATED VALUES NEED CONVERTING
*
         CCY.MKT=1
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF BROKER.COMMISSION THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ENL.CURRENCY,1>,BROKER.COMMISSION,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
            BROKER.COMMISSION = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF STOCK.EXCHANGE.FEES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ENL.CURRENCY,1>,STOCK.EXCHANGE.FEES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
            STOCK.EXCHANGE.FEES = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF OTHER.FOREIGN.FEES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ENL.CURRENCY,1>,OTHER.FOREIGN.FEES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
            OTHER.FOREIGN.FEES = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF COMMISSION.LOCAL.CHARGES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.ENL.CURRENCY,1>,COMMISSION.LOCAL.CHARGES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN E = ETEXT ; GOTO BRK
            COMMISSION.LOCAL.CHARGES = TMP
         END
      END
*------------------------------------------------------------------------
*
*
      READV DP FROM F.CCY, CCY.OF.TRADE, EB.CUR.NO.OF.DECIMALS ELSE
         E = 'SC.RTN.REC.NOT.FOUND.FILE.F.CURRENCY':FM:'NLG':VM:'F.CURRENCY'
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
*------------------------------------------------------------------------
*
* RETURN TO CALLING PROGRAM
*
      RETURN
*----------*
* ERROR    *
*----------*
EXBRK:
      E ="SC.RTN.RATE.OUT.TOL.6"
BRK:
      CALL ERR
      CALL PGM.BREAK
      STOP
*
*
   END
