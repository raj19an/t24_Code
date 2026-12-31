*-----------------------------------------------------------------------------
* <Rating>-19</Rating>
*-----------------------------------------------------------------------------
* Version 16 29/05/01  GLOBUS Release No. 200511 31/10/05
* Version 9.1.0A released on 29/09/89
      SUBROUTINE FT.DEBIT.SMT
*========================================================================
* Module 27316
*
* 08/04/92 - GB9200199
*            Show the customer name of the credit account if
*            the txn type is AC HY9200603
*
* 08/04/11 - Task 188935
*            Should display Internal account Narrative also.
*
* This program moves FT debit.descriptive.smts if required to std.entry
*========================================================================
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.ACCOUNT
$INSERT I_F.CUSTOMER.CHARGE
$INSERT I_F.FUNDS.TRANSFER
$INSERT I_FTSEEQU
$INSERT I_F.CUSTOMER
$INSERT I_F.FT.APPL.DEFAULT
$INSERT I_F.FT.GROUP.CONDITION
$INSERT I_F.FT.TXN.TYPE.CONDITION
$INSERT I_F.AGENCY
$INSERT I_F.FT.COMMISSION.TYPE
$INSERT I_F.FT.CHARGE.TYPE
$INSERT I_F.FTCOM
*========================================================================
* Initialise
*
*========================================================================
* Move beneficiary narrative to additional narrative
*
      CNT = 1
      IF R.NEW(FT.TRANSACTION.TYPE)[1,2] NE "AC" THEN
         LINECNT = COUNT(R.NEW(FT.BEN.CUSTOMER),VM) + 1
***!      IF R.NEW(FT.BEN.CUSTOMER) <> "" THEN
***!      IF LINECNT > 1 THEN
* Have to set up swift code in de.translation in delivery
* Have to set up swift code in de.translation in delivery
***!         R.STD.ENTRY<SE.ADD.NARR,CNT> = "::59"
***!         CNT = CNT + 1
***!      END
         FOR AV = 1 TO LINECNT
            IF R.NEW(FT.BEN.CUSTOMER)<1,AV> NE "" THEN
               R.STD.ENTRY<SE.ADD.NARR,CNT> = R.NEW(FT.BEN.CUSTOMER)<1,AV>
               CNT = CNT + 1
            END
         NEXT AV
      END ELSE                           ; * Show Credit ACCT title
         IF R.NEW(FT.CREDIT.ACCT.NO) THEN
            R.STD.ENTRY<SE.ADD.NARR> = R.CREDIT.ACCT(AC.ACCOUNT.TITLE.1)
            CNT += 1
         END
      END
*
* Move account with bank narrative to additional narrative
*
      LINECNT = COUNT(R.NEW(FT.ACCT.WITH.BANK),VM) + 1
***!      IF R.NEW(FT.ACCT.WITH.BANK) <> "" THEN
***!      IF LINECNT > 1 THEN
* Have to set up swift code in de.translation in delivery
***!         R.STD.ENTRY<SE.ADD.NARR,CNT> = "::57A"
***!         CNT = CNT + 1
***!      END
      FOR AV = 1 TO LINECNT
         IF R.NEW(FT.ACCT.WITH.BANK)<1,AV> NE "" THEN
            R.STD.ENTRY<SE.ADD.NARR,CNT> = R.NEW(FT.ACCT.WITH.BANK)<1,AV>
            CNT = CNT + 1
         END
      NEXT AV
*
* Move payment details narrative to additional narrative
*
      LINECNT = COUNT(R.NEW(FT.PAYMENT.DETAILS),VM) + 1
***!      IF R.NEW(FT.PAYMENT.DETAILS) <> "" THEN
***!      IF LINECNT > 1 THEN
***!         R.STD.ENTRY<SE.ADD.NARR,CNT> = "::70"
***!         CNT = CNT + 1
***!      END
      FOR AV = 1 TO COUNT(R.NEW(FT.PAYMENT.DETAILS),VM) + 1
         IF R.NEW(FT.PAYMENT.DETAILS)<1,AV> NE "" THEN
            R.STD.ENTRY<SE.ADD.NARR,CNT> = R.NEW(FT.PAYMENT.DETAILS)<1,AV>
            CNT = CNT + 1
         END
      NEXT AV
*------------------------------------------------------------------------
* Return to calling routine
*
      RETURN
   END

