* Version 6 16/05/01  GLOBUS Release No. 200508 29/07/05
*-----------------------------------------------------------------------------
* <Rating>5123</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE SC.SE.CALC.BE (MAT VALU)
      DIM VALU(55)
      Z = 99                             ; * DEFAULT ATTRIBUTE
      CCY.MKT = 1                        ; * HARD CODE MARKET CURRENCY TO 1
* ASSUMING CALCULATION TYPE IS 1 FOR NOW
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
$INSERT I_F.STK.EXC.BE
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
      READ ST.REC FROM SECTYP, SECURITY.NO ELSE
         E = 'SC.RTN.REC.NOT.FOUND.ON.FILE.F.SECURITY.MASTER.2':FM:SECURITY.NO:VM:'F.SECURITY MASTER'
         GOTO BRK
      END
*
* READ STOCK EXCHANGE RECORD
*
      CALL OPF ("F.STK.EXC.BE",STK.EXC.F)
      READ EX.REC FROM STK.EXC.F, "BE" ELSE
         E = 'SC.RTN.REC.NOT.FOUND.ON.FILE.F.STK.EXC.BE':FM:"BE":VM:"F.STK.EXC.BE"
         GOTO BRK
      END
*
      BROKER.COMMISSION = 0
      STOCK.EXCHANGE.FEES = 0
      OTHER.FOREIGN.FEES = 0
      COMMISSION.LOCAL.CHARGES = 0
*
      BR.BRKG.CAT = EX.REC<SC.EBE.BR.BROKRGE.CAT>
      BR.BRKG.DB.TR.CODE = EX.REC<SC.EBE.BR.DB.TRANS.CODE>
      BR.BRKG.CR.TR.CODE = EX.REC<SC.EBE.BR.CR.TRANS.CODE>
      BR.BRKG.AMT = 0
*
      CL.BRKG.CAT = EX.REC<SC.EBE.CL.BROKRGE.CAT>
      CL.BRKG.DB.TR.CODE = EX.REC<SC.EBE.CL.DB.TRANS.CODE>
      CL.BRKG.CR.TR.CODE = EX.REC<SC.EBE.CL.CR.TRANS.CODE>
      CL.BRKG.AMT = 0
*
      BR.COMM.CAT = EX.REC<Z>
      BR.COMM.DB.TR.CODE = EX.REC<Z>
      BR.COMM.CR.TR.CODE = EX.REC<Z>
      BR.COMM.AMT = 0
*
      CL.COMM.CAT = EX.REC<SC.EBE.CL.COMMISSN.CAT>
      CL.COMM.DB.TR.CODE = EX.REC<SC.EBE.CL.COM.DB.TRANS.CD>
      CL.COMM.CR.TR.CODE = EX.REC<SC.EBE.CL.COM.CR.TRANS.CD>
      CL.COMM.AMT = 0
*
      BR.FOR.CAT = EX.REC<SC.EBE.BR.FOREIGN.CAT>
      BR.FOR.DB.TR.CODE = EX.REC<SC.EBE.BR.FOR.DB.TRANS.CD>
      BR.FOR.CR.TR.CODE = EX.REC<SC.EBE.BR.FOR.CR.TRANS.CD>
      BR.FOR.AMT = 0
*
      CL.FOR.CAT = EX.REC<SC.EBE.CL.FOREIGN.CAT>
      CL.FOR.DB.TR.CODE = EX.REC<SC.EBE.CL.FOR.DB.TRANS.CD>
      CL.FOR.CR.TR.CODE = EX.REC<SC.EBE.CL.FOR.CR.TRANS.CD>
      CL.FOR.AMT = 0
*
      IF LOCAL6 THEN RETURN              ; * ONLY GET CATEGORIES AND DEBIT/CREDIT TRANS CODES
*
      GAMT=""
      IF CCY.OF.TRADE = EX.REC<SC.EBE.CURRENCY,1> THEN GAMT=G.AMT.TRADE.CCY
*
* ADD UP ALL NOMINAL NO/AMOUNTS, CALCULATE INDIVIDUAL GROSS AMTS
*
      CCY.MKT = 1                        ; * HARD CODED CURRENCY MARKET TO 1
      NOM.NO = 0                         ; * RESET TOTAL NO OF SHARES
      NAMT = ""                          ; * RESET ARRAY OF TRADE PRICE GROSS AMOUNTS
      CONV.TP = ""                       ; * RESET TRADE PRICES ARRAY
      NOMS = ""                          ; * RESET NO. OF SHARES ARRAY
      GNAMT = 0                          ; * RESET GROSS NOMINAL AMOUNT TOTAL
      V$NUM = COUNT(NOMINAL.NO,SM) + 1   ; * COUNT NO OF TRADE PRICES
      FOR I = 1 TO V$NUM                 ; * FOR ALL TRADE PRICES
         CONV.TP = REPLACE(CONV.TP,1,I,0,TRADE.PRICE<1,1,I>)           ; * COPY TRADE PRICE
         NOMS = REPLACE(NOMS,1,I,0,NOMINAL.NO<1,1,I>)        ; * COPY NO. OF SHARES
         NOM.NO = NOM.NO + NOMS<1,I>     ; * ACCUMALATE TOTAL NO OF SHARES
         NAMT = REPLACE(NAMT,1,I,0,CONV.TP<1,I> * NOMS<1,I>)           ; * CALCULATE NOMINAL AMOUNT FOR A TRADE PRICE AND NO. OF SHARES
         IF GAMT = "" THEN
*
*** CONVERT NOMINAL GROSS (i,e NO. SHARES x TRADE PRICE)
*
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,NAMT<1,I>,EX.REC<SC.EBE.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            NAMT<1,I> = TMP
*
*** CONVERT TRADE PRICES TO NEW CURRENCY
*
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,CONV.TP<1,I>,EX.REC<SC.EBE.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            CONV.TP<1,I> = TMP
         END
*
***
*
         GNAMT = GNAMT + NAMT<1,I>       ; * ACCUMALATE GROSS NOMINAL AMOUNTS (CONVERTED)
      NEXT I
*
* CONVERT NOMINAL FORM SECURITY CURR TO EXCH CURR
*
      IF CCY.OF.SECURITY # EX.REC<SC.EBE.CURRENCY,1> THEN
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         CALL EXCHRATE (CCY.MKT,CCY.OF.SECURITY,NOM.NO,EX.REC<SC.EBE.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
         IF ETEXT <> "" THEN GOTO EXBRK  ; * EXCHANGE RATE CONVERSION ERROR
         NOM.NO = TMP
      END
*
      IF GAMT = "" THEN
*
*** GROSS AMOUNTS NEED CONVERTING INTO COUNTRY'S CURRENCY
*
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE = "" ; TMP = ""
         CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,G.AMT.TRADE.CCY,EX.REC<SC.EBE.CURRENCY,1>,GAMT,D1,D2,D3,D4,RET.CODE)
         IF ETEXT <> "" THEN GOTO EXBRK  ; * EXCHANGE RATE CONVERSION ERROR
         IF INTEREST.AMT THEN
            D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE = "" ; TMP = ""
            CALL EXCHRATE (CCY.MKT,CCY.OF.TRADE,INTEREST.AMT,EX.REC<SC.EBE.CURRENCY,1>,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            INTEREST.AMT = TMP
         END
      END
      GAIMT=GAMT+INTEREST.AMT
      IMATURITY.DATE=ICONV(MATURITY.DATE,"D") ; IVLUE.DATE=ICONV(VLUE.DATE,"D")
      DIFF.DAYS=ABS(IMATURITY.DATE-IVLUE.DATE)
      ITRADE.DATE=ICONV(VALU(2),"D")
      TRADE.DIFF = ABS(ITRADE.DATE-IVLUE.DATE)
*
*
*-----------------------------------------------------------------------
*
* CALCULATE BROKER BROKERAGE
*
*----------------------------------------------------------------------
      AMT = 0
      BC.AMT = 0
      IF CUSTOMER.FLAG = "B" OR CUSTOMER.FLAG = "C" THEN
         BEGIN CASE
            CASE TRADE.DIFF < 4
* CASH TRANSACTIONS
               BEGIN CASE
                  CASE ST.REC<SC.SCM.BOND.OR.SHARE> = "S"
* Shares
                     AMT = EX.REC<SC.EBE.CT.SH.BASIC.CHG>
                     V$NUM = COUNT(EX.REC<SC.EBE.CT.SH.BC.LVL>,VM) + (EX.REC<SC.EBE.CT.SH.BC.LVL> # '')
                     FOR I = 1 TO V$NUM
*              IF (GAMT - EX.REC<SC.EBE.CT.SH.BC.LVL,I>) < 0 THEN
                        IF (GAMT - EX.REC<SC.EBE.CT.SH.BC.LVL,I>) LE 0 THEN
                           AMT = AMT + (GAMT * EX.REC<SC.EBE.CT.SH.BC.RATE,I>) / 100
                           GOTO EX1
                        END
                     NEXT I
EX1:
                     V$NUM = COUNT(NOMS<1>,VM) + (NOMS<1> # '')
                     FOR X = 1 TO V$NUM
*              IF (NAMT<1,X> - EX.REC<SC.EBE.CT.SH.PC.LEVEL.1>) < 0 THEN
                        IF (NAMT<1,X> - EX.REC<SC.EBE.CT.SH.PC.LEVEL.1>) LE 0 THEN
                           AMT = AMT + (NAMT<1,X> * EX.REC<SC.EBE.CT.SH.PC.LVL1.RATE>) / 100
                           GOTO EX2
                        END
                        V$NUM = COUNT(EX.REC<SC.EBE.CT.SH.PC.LVL>,VM) + (EX.REC<SC.EBE.CT.SH.PC.LVL> # '')
                        FOR I = 1 TO V$NUM
                           IF (NAMT<1,X> - EX.REC<SC.EBE.CT.SH.PC.LVL,I>) LE 0 THEN
                              AMT = AMT + (NOMS<1,X> * EX.REC<SC.EBE.CT.SH.PC.RATE,I>)
                              GOTO EX2
                           END
                        NEXT I
EX2:
                     NEXT X
                     IF AMT > (GAMT * EX.REC<SC.EBE.CT.SH.MAX.CHG.RATE> / 100) THEN AMT = (GAMT * EX.REC<SC.EBE.CT.SH.MAX.CHG.RATE> / 100)
                  CASE ST.REC<SC.SCM.BOND.OR.SHARE> = "B" AND ST.REC<SC.SCM.MUNICIPAL.GOVT> <> "NO"
* Bonds (Public Sector)
                     BC.AMT = EX.REC<SC.EBE.CT.PBD.BASIC.CHG>
                     V$NUM = COUNT(EX.REC<SC.EBE.CT.PBD.BC.LVL>,VM) + (EX.REC<SC.EBE.CT.PBD.BC.LVL> # '')
                     FOR I = 1 TO V$NUM
                        IF (GAIMT - EX.REC<SC.EBE.CT.PBD.BC.LVL,I>) LE 0 THEN
                           AMT = BC.AMT + (GAIMT * EX.REC<SC.EBE.CT.PBD.BC.RATE,I>) / 100
                           GOTO EX3
                        END
                     NEXT I
EX3:
                  CASE ST.REC<SC.SCM.BOND.OR.SHARE> = "B" AND ST.REC<SC.SCM.MUNICIPAL.GOVT> = "NO" AND ST.REC<SC.SCM.CONVERTIBLE.FLAG> = "NO"
* Bonds
                     BEGIN CASE
                        CASE DIFF.DAYS < 365
                           BC.AMT = EX.REC<SC.EBE.CT.BD.BASIC.CHG>
                           V$NUM = COUNT(EX.REC<SC.EBE.CT.BD.BC.LVL>,VM) + (EX.REC<SC.EBE.CT.BD.BC.LVL> # '')
                           FOR I = 1 TO V$NUM
*                  IF (GAIMT - EX.REC<SC.EBE.CT.BD.BC.LVL,I>) < 0 THEN
                              IF (GAIMT - EX.REC<SC.EBE.CT.BD.BC.LVL,I>) LE 0 THEN
                                 AMT = BC.AMT + (GAIMT * EX.REC<SC.EBE.CT.BD.BC.RATE,I>) / 100
                                 GOTO EX4
                              END
                           NEXT I
EX4:
                        CASE 1
                           BC.AMT = EX.REC<SC.EBE.CT.OBD.BASIC.CHG>
                           V$NUM = COUNT(EX.REC<SC.EBE.CT.OBD.BC.LVL>,VM) + (EX.REC<SC.EBE.CT.OBD.BC.LVL> # '')
                           FOR I = 1 TO V$NUM
*                  IF (GAIMT - EX.REC<SC.EBE.CT.OBD.BC.LVL,I>) < 0 THEN
                              IF (GAIMT - EX.REC<SC.EBE.CT.OBD.BC.LVL,I>) LE 0 THEN
                                 AMT = BC.AMT + (GAIMT * EX.REC<SC.EBE.CT.OBD.BC.RATE,I>) / 100
                                 GOTO EX5
                              END
                           NEXT I
EX5:
                     END CASE
                  CASE ST.REC<SC.SCM.BOND.OR.SHARE> = "B" AND ST.REC<SC.SCM.CONVERTIBLE.FLAG> = "Y"
* Convertible Bonds
                     BC.AMT = EX.REC<SC.EBE.CT.SH.BASIC.CHG>
                     V$NUM = COUNT(EX.REC<SC.EBE.CT.SH.BC.LVL>,VM) + (EX.REC<SC.EBE.CT.SH.BC.LVL> # '')
                     FOR I = 1 TO V$NUM
*              IF (GAMT - EX.REC<SC.EBE.CT.SH.BC.LVL,I>) < 0 THEN
                        IF (GAMT - EX.REC<SC.EBE.CT.SH.BC.LVL,I>) LE 0 THEN
                           BC.AMT = BC.AMT + (GAMT * EX.REC<SC.EBE.CT.SH.BC.RATE,I>) / 100
                           GOTO EX6
                        END
                     NEXT I
EX6:
                     V$NUM = COUNT(EX.REC<SC.EBE.CT.SH.PC.LVL>,VM) + (EX.REC<SC.EBE.CT.SH.PC.LVL> # '')
                     FOR I = 1 TO V$NUM
                        IF (GAMT - EX.REC<SC.EBE.CT.SH.PC.LVL,I>) LE 0 THEN
                           BC.AMT = BC.AMT + (NOM.NO * EX.REC<SC.EBE.CT.SH.PC.RATE,I>)
                           GOTO EX7
                        END
                     NEXT I
EX7:
                     IF BC.AMT > (GAMT * EX.REC<SC.EBE.CT.SH.MAX.CHG.RATE> / 100) THEN BC.AMT = (GAMT * EX.REC<SC.EBE.CT.SH.MAX.CHG.RATE> / 100)
                     AMT = BC.AMT
               END CASE
            CASE TRADE.DIFF > 3
* FORWARD TRANSACTIONS
* All Types of securities
               BC.AMT = EX.REC<SC.EBE.FT.SEC.BASIC.CHG>
               V$NUM = COUNT(EX.REC<SC.EBE.FT.SEC.BC.LVL>,VM) + (EX.REC<SC.EBE.FT.SEC.BC.LVL> # '')
               FOR I = 1 TO V$NUM
*          IF (GAIMT - EX.REC<SC.EBE.FT.SEC.BC.LVL,I>) < 0 THEN
                  IF (GAIMT - EX.REC<SC.EBE.FT.SEC.BC.LVL,I>) LE 0 THEN
                     AMT = BC.AMT + (GAIMT * EX.REC<SC.EBE.FT.SEC.BC.RATE,I>) / 100
                     GOTO EX8
                  END
               NEXT I
EX8:
               IF AMT < (EX.REC<SC.EBE.FT.MIN.BRKG.PER.SH> * NOM.NO) THEN AMT = (EX.REC<SC.EBE.FT.MIN.BRKG.PER.SH> * NOM.NO)
         END CASE
         BR.BRKG.AMT = AMT
      END
*-----------------------------------------------------------------------
*
* CALCULATE CLIENT BROKERAGE
*
*----------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "C" THEN
         AMT = BR.BRKG.AMT
         BR.BRKG.AMT = 0
         CL.BRKG.AMT = AMT
      END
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
         AMT = (GAIMT * EX.REC<SC.EBE.CL.COMM.RATE>) / 100
         CL.COMM.AMT = AMT
      END
*------------------------------------------------------------------------
*
* CALCULATE BROKER FOREIGN CHARGES
*
*------------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "B" OR CUSTOMER.FLAG = "C" THEN
         BEGIN CASE
            CASE TRADE.DIFF < 4
* Cash Transactions
               AMT = (GAIMT * EX.REC<SC.EBE.BR.CT.FOR.LF.RATE>) / 100 + (GAIMT * EX.REC<SC.EBE.BR.CT.FOR.TAX.RATE>) / 100
            CASE TRADE.DIFF > 3
* Forward Transactions
               AMT = (GAIMT * EX.REC<SC.EBE.BR.FT.FOR.LF.RATE>) / 100 + (GAIMT * EX.REC<SC.EBE.BR.FT.FOR.TAX.RATE>) / 100
         END CASE
         BR.FOR.AMT = AMT
      END
*------------------------------------------------------------------------
*
* CALCULATE CLIENT FOREIGN CHARGES
*
*------------------------------------------------------------------------
      AMT = 0
      IF CUSTOMER.FLAG = "C" THEN
         AMT = BR.FOR.AMT
         BR.FOR.AMT = 0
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
      IF CCY.OF.TRADE <> EX.REC<SC.EBE.CURRENCY,1> THEN
*
*** CALCULATED VALUES NEED CONVERTING
*
         CCY.MKT=1
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF BROKER.COMMISSION THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.EBE.CURRENCY,1>,BROKER.COMMISSION,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            BROKER.COMMISSION = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF STOCK.EXCHANGE.FEES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.EBE.CURRENCY,1>,STOCK.EXCHANGE.FEES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            STOCK.EXCHANGE.FEES = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF OTHER.FOREIGN.FEES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.EBE.CURRENCY,1>,OTHER.FOREIGN.FEES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            OTHER.FOREIGN.FEES = TMP
         END
         D1="" ; D2="" ; D3="" ; D4="" ; RET.CODE="" ; TMP=""
         IF COMMISSION.LOCAL.CHARGES THEN
            CALL EXCHRATE (CCY.MKT,EX.REC<SC.EBE.CURRENCY,1>,COMMISSION.LOCAL.CHARGES,CCY.OF.TRADE,TMP,D1,D2,D3,D4,RET.CODE)
            IF ETEXT <> "" THEN GOTO EXBRK         ; * EXCHANGE RATE CONVERSION ERROR
            COMMISSION.LOCAL.CHARGES = TMP
         END
      END
*------------------------------------------------------------------------
*
*
      READV DP FROM F.CCY, CCY.OF.TRADE, EB.CUR.NO.OF.DECIMALS ELSE
         E = 'SC.RTN.REC.MISS.FILE.F.CURRENCY':FM:"BEF":VM:F.CURRENCY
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
      E = ETEXT
BRK:
      CALL ERR
      CALL PGM.BREAK
      STOP
*
*
   END
