*-----------------------------------------------------------------------------
* <Rating>-21</Rating>
*-----------------------------------------------------------------------------
* Version 16 29/05/01  GLOBUS Release No. 200511 31/10/05
* Version 9.1.0A released on 29/09/89
      SUBROUTINE FT.CREDIT.SMT
*========================================================================
* Module 27317
*
** 08/04/92 - GB9200199
**            Show the DEBIT account customer for AC transactions
**            HY9200603
**
* This program  moves FT credit.descriptive.smts if required to std.entry
*
* =======================================================================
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
* =======================================================================
* Initialise
*
******** DEREK HOULTON 12 MAY 87
*
      CNT=1
********
* =======================================================================
* Move ordering.customer narrative to additional.narrative
*
      LINECNT = COUNT(R.NEW(FT.ORDERING.CUST),VM) + 1
***!      IF R.NEW(FT.ORDERING.CUST) <> "" THEN
***!      IF LINECNT > 1 THEN
* Have to set de.translation for code
***!         R.STD.ENTRY<SE.ADD.NARR,CNT> = "::50"
***!         CNT = CNT + 1
***!      END
****?  CNT = 1
      FOR AV = 1 TO LINECNT
         IF R.NEW(FT.ORDERING.CUST)<1,AV> NE "" THEN
            R.STD.ENTRY<SE.ADD.NARR,CNT> = R.NEW(FT.ORDERING.CUST)<1,AV>
            CNT = CNT + 1
         END
      NEXT AV
*
* Move ordering.bank narrative to additional.narrative
*
      LINECNT = COUNT(R.NEW(FT.ORDERING.BANK),VM) + 1
***!      IF R.NEW(FT.ORDERING.BANK) <> "" THEN
***!      IF LINECNT > 1 THEN
* Have to set de.translation for code
***!         R.STD.ENTRY<SE.ADD.NARR,CNT> = "::52A"
***!         CNT = CNT + 1
***!      END
      FOR AV = 1 TO COUNT(R.NEW(FT.ORDERING.BANK),VM) + 1
         IF R.NEW(FT.ORDERING.BANK)<1,AV> NE "" THEN
            R.STD.ENTRY<SE.ADD.NARR,CNT> = R.NEW(FT.ORDERING.BANK)<1,AV>
            CNT = CNT + 1
         END
      NEXT AV
*
** HY9200603 Show the Ordering cust from the customer name if not present
*
      IF R.STD.ENTRY<SE.ADD.NARR> = "" AND R.NEW(FT.TRANSACTION.TYPE)[1,2] = "AC" THEN
         R.STD.ENTRY<SE.ADD.NARR> = R.DEBIT.ACCT(AC.ACCOUNT.TITLE.1)
         CNT += 1
      END
*
* Move payment.details narrative to additional.narrative
*
      LINECNT = COUNT(R.NEW(FT.PAYMENT.DETAILS),VM) + 1
***!      IF R.NEW(FT.PAYMENT.DETAILS) <> "" THEN
***!      IF LINECNT > 1 THEN
* Have to set de.translation for code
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
