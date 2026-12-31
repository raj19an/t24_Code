*-----------------------------------------------------------------------------
* <Rating>170</Rating>
*-----------------------------------------------------------------------------
* Version 8 27/09/94  GLOBUS Release No. 200602 09/01/06
* Version 9.1.0A released on 29/09/89
      SUBROUTINE E.STMT.TDATE.FILL.CH
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.STMT.ENTRY
$INSERT I_F.ACCOUNT
$INSERT I_F.SECURITY.MASTER
$INSERT I_F.SEC.TRADE
$INSERT I_F.DIARY
$INSERT I_F.DIARY.TYPE
$INSERT I_F.TRANSACTION
$INSERT I_F.FD.FID.ORDER
$INSERT I_F.FOREX
$INSERT I_F.MM.MONEY.MARKET
*
MAIN.PARA:
*=========
*
* Select file to be read
*
      YKEY = O.DATA
      Y.ID = FIELD(YKEY,"*",2)
      Y.AC.NO = FIELD(YKEY,"*",1)
      YF.FILE = "F.STMT.ENTRY"
*
* Read the correct record and store in R.RECORD
*
      GOSUB READ.FILE
      R.RECORD = ""
      IF Y.REC <> "" THEN
*
         R.RECORD<1> = Y.REC<AC.STE.ACCOUNT.NUMBER>
         R.RECORD<2> = Y.REC<AC.STE.CUSTOMER.ID>
         IF Y.REC<AC.STE.CURRENCY> <> "" THEN
            R.RECORD<3> = Y.REC<AC.STE.CURRENCY>
         END ELSE R.RECORD<3> = LCCY
         R.RECORD<4> = Y.REC<AC.STE.VALUE.DATE>
         R.RECORD<5> = Y.REC<AC.STE.TRANSACTION.CODE>
         R.RECORD<6> = Y.REC<AC.STE.TRANS.REFERENCE>
         R.RECORD<7> = Y.REC<AC.STE.BOOKING.DATE>
*
         IF Y.REC<AC.STE.AMOUNT.FCY> <> "" THEN
            R.RECORD<8> = Y.REC<AC.STE.AMOUNT.FCY>
         END ELSE
            R.RECORD<8> = Y.REC<AC.STE.AMOUNT.LCY>
         END
         R.RECORD<10> = Y.REC<AC.STE.NARRATIVE>
*
*  Modification for RFM EB8801076
*
         IF R.RECORD<6>[1,2] = 'LD' THEN
         END ELSE
            R.RECORD<9> = ''
         END
*
*  End of Modification for RFM EB8801076

*** PIF GB9200189
         Y.INPUT = Y.REC<AC.STE.INPUTTER>
         R.RECORD<30> = FIELD(Y.INPUT,'_',2)
*** PIF GB9200189 END
*
* CB8800866. If no entries have been selected get the currency from
* the account record.
*
      END ELSE
*
         F.ACCOUNT = ""
         CALL OPF("F.ACCOUNT",F.ACCOUNT)
*
***!         READ YR.ACCOUNT FROM F.ACCOUNT, Y.AC.NO ELSE YR.ACCOUNT = ""
         ACC.READ.ERR = '' ; YR.ACCOUNT = ''
         CALL F.READ("F.ACCOUNT", Y.AC.NO, YR.ACCOUNT, F.ACCOUNT, ACC.READ.ERR)
         R.RECORD<3> = YR.ACCOUNT<AC.CURRENCY>
      END
****POPULATE START AND END DATE**********
      LOCATE 'SELECTION.DATE' IN ENQ.SELECTION<2,1> SETTING YSEL.POS THEN
         BEGIN CASE
            CASE ENQ.SELECTION<3,YSEL.POS> = 'RG'
               R.RECORD<20> = ENQ.SELECTION<4,YSEL.POS>[' ',1,1]
               R.RECORD<21> = ENQ.SELECTION<4,YSEL.POS>[' ',2,1]
            CASE ENQ.SELECTION<3,YSEL.POS> = 'EQ'
               R.RECORD<20> = ENQ.SELECTION<4,YSEL.POS>
               R.RECORD<21> = ENQ.SELECTION<4,YSEL.POS>
            CASE ENQ.SELECTION<3,YSEL.POS> = 'GE'
               R.RECORD<20> = ENQ.SELECTION<4,YSEL.POS>
               R.RECORD<21> = TODAY
            CASE ENQ.SELECTION<3,YSEL.POS> = 'GT'
               R.RECORD<20> = ENQ.SELECTION<4,YSEL.POS>+1
               R.RECORD<21> = TODAY
         END CASE
      END
***   END POPULATE START AND END DATE
      RETURN
*
READ.FILE:
*=========
      F.FILE = ""
      CALL OPF(YF.FILE,F.FILE)
*
      Y.REC = ""
      READ Y.REC FROM F.FILE, Y.ID ELSE Y.REC = ""
      RETURN
*
   END
