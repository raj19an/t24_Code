* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-13</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE BOOK.DATE.PC.ENTRIES.BUILD(MAT YR.ENTRY)
*****************************************************************************************
** 09/05/2002 - GLOBUS_EN_10000771
** YR.ENTRY is the stmt.entry record that is passed to this routine from PC.ACCT.ACTIVITY.
** This routine will update the daily balances in BOOK.DATED.BALANCE file.
**
** 06/06/2002 - GLOBUS_BG_100001304
**              Bug Fix to update BOOK.DATED.BALANCE file
** 15/06/2002 - GLOBUS_BG_100001403
**              Fixed wrong updation of Closing Balance in Book.Dated.Balance
*****************************************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.BOOK.DATED.BALANCE
$INSERT I_F.STMT.ENTRY
$INSERT I_F.MI.PARAMETER
*
      GOSUB INITIALISE
*
      CALL DBR('MI.PARAMETER':FM:MI.PARAM.BUILD.BD.BALANCES,"SYSTEM",BUILD.BD.BALANCES)
* Update the balances only if BUILD.BD.BALANCES is set to yes.
      IF BUILD.BD.BALANCES <> 'YES' THEN
         RETURN
      END
      ACCT.ID = YR.ENTRY(AC.STE.ACCOUNT.NUMBER)
      ACCOUNTING.DATE = YR.ENTRY(AC.STE.PC.PERIOD.END)<1,1>
      PC.APPLIED = YR.ENTRY(AC.STE.PC.APPLIED)
* If PC.Applied is 'Y' in one of the multivalue set of PC.PERIOD then no need to process.
      LOCATE 'Y' IN PC.APPLIED<1> SETTING ALREADY THEN
         RETURN
      END
* If PC.APPLIED = 'Y' it means that the Book.dated.balance file is already updated. Hence Check
* this here.
*  Get the amount and add to total.debits or credits accordingly
      AMOUNT = YR.ENTRY(AC.STE.AMOUNT.FCY)
      IF NOT(AMOUNT) THEN
         AMOUNT = YR.ENTRY(AC.STE.AMOUNT.LCY)
      END
      IF AMOUNT > 0 THEN
         TOTAL.CREDITS += AMOUNT
      END ELSE
         TOTAL.DEBITS += AMOUNT
      END
*
      R.BOOK.DATED.BALANCE = ''
* This routine will read the record from BOOK.DATED.BALANCE and update the day's balances
      CALL BDB.INSERT.BALANCE(ACCT.ID,ACCOUNTING.DATE,TOTAL.DEBITS,TOTAL.CREDITS)
** Read the BOOK.DATED.BALANCE record for updating future days & months balances
      BOOK.DATED.BALANCE.ID = ACCT.ID:'-':ACCOUNTING.DATE[1,6]
      CALL F.READ(FN.BOOK.DATED.BALANCE,BOOK.DATED.BALANCE.ID,R.BOOK.DATED.BALANCE,F.BOOK.DATED.BALANCE,YERR)
      IF R.BOOK.DATED.BALANCE THEN
*Update the balances for future days in the current month - only applicable for PC entries
         UPD.YR.MNTH = ACCOUNTING.DATE[1,6]
         GOSUB UPDATE.DAY.BALANCES
*Update the balances for future months - only applicable for PC entries
         TO.UPDATE = 1                   ; * BG_100001304
         GOSUB UPDATE.FUTURE.BALANCES
      END
      RETURN



UPDATE.DAY.BALANCES:
      UPD.DAY.NO = ACCOUNTING.DATE[7,2]
** Update the remaining Day.Nos Balance in the year.month record
      DAY.NO.ARR = R.BOOK.DATED.BALANCE<BDB.DAY.NO>
      LOOP
         REMOVE DAY.NO FROM DAY.NO.ARR SETTING MARKER
      WHILE DAY.NO:MARKER
         LOCATE DAY.NO IN R.BOOK.DATED.BALANCE<BDB.DAY.NO,1> BY 'AR' SETTING MARKER THEN
** Check Day.NO > UPD.DAY.NO. This check is
** required to update the balances for the remaining days of the process month.
** WHen calling this piece of code in UPDATE.FUTURE.BALANCES this check is not
** needed as all the days balances have to be updated
            IF ACCOUNTING.DATE[1,6] = UPD.YR.MNTH THEN
** Condition DAY.NO = UPD.DAY.NO balances already updated in routine BDB.INSERT.BALANCE
** So need not update here
               IF DAY.NO > UPD.DAY.NO THEN
                  R.BOOK.DATED.BALANCE<BDB.BALANCE,MARKER> += TOTAL.DEBITS + TOTAL.CREDITS
* BG_100001403 - Deleted line TO.UPDATE = 1 since the Closing Balance was updated twice
* when accounting date is equal to UPD.YR.MNTH as the CB is already updated by
* the routine BDB.INSERT.BALANCE
               END
            END ELSE
               R.BOOK.DATED.BALANCE<BDB.BALANCE,MARKER> += TOTAL.DEBITS + TOTAL.CREDITS
               TO.UPDATE = 1             ; * BG_100001304
            END
         END
      REPEAT
      IF TO.UPDATE = 1 THEN              ; * BG_100001304
         R.BOOK.DATED.BALANCE<BDB.CLOSING.BALANCE> += TOTAL.DEBITS + TOTAL.CREDITS
         TO.UPDATE = 0                   ; * BG_100001304
      END
      CALL F.WRITE(FN.BOOK.DATED.BALANCE,BOOK.DATED.BALANCE.ID,R.BOOK.DATED.BALANCE)
      CALL JOURNAL.UPDATE('BOOK.DATED.BALANCE')
      RETURN


UPDATE.FUTURE.BALANCES:
      UPD.YR.MNTH = ACCOUNTING.DATE[1,6]
*Update balances for all Year.Month until today
      LOOP
**This code takes care of the change over of year & month
         IF UPD.YR.MNTH[5,2] EQ '12' THEN
            UPD.YR = UPD.YR.MNTH[1,4] + 1
            UPD.YR.MNTH = UPD.YR:'01'
         END ELSE
            UPD.YR.MNTH += 1
         END
**
         BOOK.DATED.BALANCE.ID = ACCT.ID:'-':UPD.YR.MNTH
         R.BOOK.DATED.BALANCE = ''
         CALL F.READ(FN.BOOK.DATED.BALANCE,BOOK.DATED.BALANCE.ID,R.BOOK.DATED.BALANCE,F.BOOK.DATED.BALANCE,ERR1)
         IF R.BOOK.DATED.BALANCE THEN
            DAY.NO.ARR=''
            R.BOOK.DATED.BALANCE<BDB.OPENING.BALANCE> += TOTAL.DEBITS + TOTAL.CREDITS
** Call this paragraph to update the balance for each day.
            GOSUB UPDATE.DAY.BALANCES
         END
      UNTIL UPD.YR.MNTH >= TODAY[1,6]
      REPEAT
      RETURN



INITIALISE:

      FN.BOOK.DATED.BALANCE='F.BOOK.DATED.BALANCE'
      F.BOOK.DATED.BALANCE=''
      CALL OPF(FN.BOOK.DATED.BALANCE,F.BOOK.DATED.BALANCE)

      FN.STMT.ENTRY='F.STMT.ENTRY'
      F.STMT.ENTRY=''
      CALL OPF(FN.STMT.ENTRY,F.STMT.ENTRY)

      TOTAL.DEBITS = 0 ; TOTAL.CREDITS = 0
      TO.UPDATE = 0                      ; * BG_100001304
      RETURN
   END
