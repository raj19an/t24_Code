* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>2343</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DR.UPDATE.MD(LIMITS.ACTION)

* New routine for updating MD limit from Drawing

* 05/06/02 - BG_100001248
*            QA fixes for Shipping guarantee

* 04/10/02 - BG_100002192
*            Drawing reversal does not update MD limit.
*
* 06/09/10 - 41842: Amend Lending routines to use the Customer Service API's
*
*-----------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.LETTER.OF.CREDIT
$INSERT I_F.DRAWINGS
$INSERT I_LC.COMMON
$INSERT I_F.MD.DEAL
$INSERT I_F.MD.PROV.BALANCES
$INSERT I_F.ACCOUNT
$INSERT I_CustomerService_Parent
*-----------------------------------------------------------------
      GTEE = R.NEW(TF.DR.GTEE.REFERENCE)
      GTEE.LAST = R.NEW.LAST(TF.DR.GTEE.REFERENCE)
      GTEE.OLD = R.OLD(TF.DR.GTEE.REFERENCE)

      IF NOT(GTEE) AND NOT(GTEE.LAST) AND NOT(GTEE.OLD) THEN RETURN

      GOSUB INITIALISE

      GOSUB PROCESS.MD.LIMITS


      RETURN

*-----------------------------------------------------------------
*===========
INITIALISE:
*===========

* Initialise all variables necessary for processing

      MD.REF = R.NEW(TF.DR.GTEE.REFERENCE)
      LAST.MD.HIT = IF R.NEW.LAST(TF.DR.GTEE.REFERENCE) THEN 1 ELSE 0
      OLD.MD.HIT = IF R.OLD(TF.DR.GTEE.REFERENCE) THEN 1 ELSE 0
      NEW.MD.HIT = IF R.NEW(TF.DR.GTEE.REFERENCE) THEN 1 ELSE 0
      LAST.PROV.AMT.REL = R.NEW.LAST(TF.DR.PROV.AMT.REL)
      OLD.PROV.AMT.REL = R.OLD(TF.DR.PROV.AMT.REL)
      NEW.PROV.AMT.REL = R.NEW(TF.DR.PROV.AMT.REL)
      POS = INDEX(MD.REC(MD.DEA.LIMIT.REFERENCE),'.',1)
      REF.NO = MD.REC(MD.DEA.LIMIT.REFERENCE)[1,POS-1]
      SERIAL.NO = MD.REC(MD.DEA.LIMIT.REFERENCE)[POS+1,9]
      MAT.DATE = MD.REC(MD.DEA.MATURITY.DATE)
      MD.CCY = MD.REC(MD.DEA.CURRENCY)
      CUSTOMER.NUMBER = MD.REC(MD.DEA.CUSTOMER)
      LIMIT.WITH.PROV = IF MD.REC(MD.DEA.INCLUDE.PROVISION) EQ 'YES' THEN 1 ELSE 0
      LIMIT.UPD = IF MD.REC(MD.DEA.LIMIT.UPD.REQD) EQ 'YES' THEN 1 ELSE 0

      RETURN


*-----------------------------------------------------------------

*=================
PROCESS.MD.LIMITS:
*=================

      BEGIN CASE

         CASE LIMITS.ACTION EQ 'U'

            GOSUB REV.LAST
            GOSUB UPD.NEW

         CASE LIMITS.ACTION EQ 'D'

            GOSUB REV.LAST
            IF OLD.MD.HIT THEN
               GOSUB UPD.OLD
            END

         CASE LIMITS.ACTION EQ 'R'

            GOSUB REV.LAST

         CASE LIMITS.ACTION EQ 'DR'

            GOSUB UPD.REV.OLD

      END CASE

      RETURN

*-----------------------------------------------------------------

*========
REV.LAST:
*========

* Reverse out any previous limit hit.

      BEGIN CASE

         CASE R.NEW.LAST(1) AND R.NEW.LAST(TF.DR.RECORD.STATUS)[2,3] NE 'HLD'    ; *BG_100001248
            IF NOT(LIMITS.ACTION MATCHES 'D':VM:'DR') THEN
               GOSUB REV.LAST.MD.LIMIT
            END

         CASE LIMITS.ACTION MATCHES 'D':VM:'DR'
            GOSUB REV.NEW.MD.LIMIT

         CASE R.OLD(1) AND LIMITS.ACTION NE 'D'
            GOSUB REV.OLD.MD.LIMIT

         CASE OTHERWISE
            GOSUB DEL.MD.LIMIT

      END CASE

      RETURN

*-----------------------------------------------------------------

*=======
UPD.NEW:
*=======

* Update the MD limit with new values.

      IF NEW.MD.HIT THEN
         PRO.AMT = R.NEW(TF.DR.PROV.AMT.REL)
         GOSUB DO.EXCH
         LIMIT.AMOUNT = DEAL.CCY.AMT+ MD.REC(MD.DEA.LIMIT.AMOUNT)
         LIMIT.KEY = R.NEW(TF.DR.GTEE.REFERENCE)
         PASS.CODE = 'VAL'
         GOSUB CALL.LIMIT.CHECK
      END

      GOSUB UPD.NEW.MD

      RETURN

*-----------------------------------------------------------------

*=======
UPD.OLD:
*=======

* Restore back the old MD limit

      GOSUB UPD.MD.OLD
      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      LIMIT.KEY = R.OLD(TF.DR.GTEE.REFERENCE)
      PASS.CODE = 'VAL'
      GOSUB CALL.LIMIT.CHECK

      RETURN

*-----------------------------------------------------------------
*=================
REV.LAST.MD.LIMIT:
*=================

      IF NOT(LAST.MD.HIT) THEN RETURN
      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      LIMIT.KEY = R.NEW.LAST(TF.DR.GTEE.REFERENCE)
      PASS.CODE = 'DEL'
      GOSUB CALL.LIMIT.CHECK
      GOSUB REV.MD.LAST

      RETURN

*-----------------------------------------------------------------
*=================
REV.OLD.MD.LIMIT:
*=================

      IF NOT(OLD.MD.HIT) THEN RETURN

      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      LIMIT.KEY = R.OLD(TF.DR.GTEE.REFERENCE)
      PASS.CODE = 'DEL'
      GOSUB CALL.LIMIT.CHECK
      GOSUB REV.MD.OLD

      IF LIMITS.ACTION EQ 'R' THEN       ; *BG_100002192+
         LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
         LIMIT.KEY = R.OLD(TF.DR.GTEE.REFERENCE)
         PASS.CODE = 'VAL'
         GOSUB CALL.LIMIT.CHECK
      END                                ; *BG_100002192-

      RETURN
*-----------------------------------------------------------------

*================
REV.NEW.MD.LIMIT:
*================

      IF NOT(NEW.MD.HIT) THEN RETURN
      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      LIMIT.KEY = R.NEW(TF.DR.GTEE.REFERENCE)
      PASS.CODE = 'DEL'
      GOSUB CALL.LIMIT.CHECK
      GOSUB REV.MD.NEW

      IF NOT(R.OLD(1)) THEN
         LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
         PASS.CODE = 'VAL'
         GOSUB CALL.LIMIT.CHECK
      END

      RETURN
*-----------------------------------------------------------------

*============
DEL.MD.LIMIT:
*============

* Always reverse out the first limit hit in MD while processing
* a drawing with MD reference.

      IF NOT(NEW.MD.HIT) THEN RETURN
      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      LIMIT.KEY = R.NEW(TF.DR.GTEE.REFERENCE)
      PASS.CODE = 'DEL'
      GOSUB CALL.LIMIT.CHECK

      RETURN

*-----------------------------------------------------------------

*===========
UPD.REV.OLD:
*===========

* Update the MD limit when RNAU status is deleted.

      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      LIMIT.KEY = MD.REF
      PASS.CODE = 'DEL'
      GOSUB CALL.LIMIT.CHECK

      GOSUB UPD.REV.MD

      LIMIT.AMOUNT = MD.REC(MD.DEA.LIMIT.AMOUNT)
      PASS.CODE = 'VAL'
      GOSUB CALL.LIMIT.CHECK

      RETURN
*-----------------------------------------------------------------

*================
CALL.LIMIT.CHECK:
*================

      customerKey = CUSTOMER.NUMBER
      customerParent = ''
      CALL CustomerService.getParent(customerKey,customerParent)
      IF ETEXT = '' THEN
         LIAB.NO = customerParent<Parent.customerLiability>
      END ELSE
         ETEXT = ''
         LIAB.NO = ''
      END

      IF LIMIT.AMOUNT GT 0 AND LIMIT.WITH.PROV AND LIMIT.UPD THEN
         CALL LIMIT.CHECK(LIAB.NO,CUSTOMER.NUMBER,REF.NO,SERIAL.NO,
            LIMIT.KEY,MAT.DATE,MD.CCY,-LIMIT.AMOUNT,'','','','','','',
            LC.YCURR.NO,'','',PASS.CODE,RETURN.CODE)

         IF RETURN.CODE THEN
            GOSUB LIMIT.ERR
         END
      END

      RETURN

*-----------------------------------------------------------------

*=========
LIMIT.ERR:
*=========

      LIMITS.ACTION = RETURN.CODE

      RETURN

*-----------------------------------------------------------------

*==========
UPD.NEW.MD:
*==========

      PRO.AMT = R.NEW(TF.DR.PROV.AMT.REL)
      GOSUB DO.EXCH
      MD.REC(MD.DEA.OUTS.PROV.AMT) -= DEAL.CCY.AMT
      IF LIMIT.UPD THEN
         IF LIMIT.WITH.PROV THEN
            MD.REC(MD.DEA.LIMIT.AMOUNT) += R.NEW(TF.DR.PROV.AMT.REL)
         END
      END
      MD.PROV.REC<MD.PRO.OUTS.PROV.AMOUNT> -= R.NEW(TF.DR.PROV.AMT.REL)
      MD.REC(MD.DEA.AUTO.EXPIRY) = 'YES'
      MD.REC(MD.DEA.DR.REFERENCE) = ID.NEW

      RETURN

*===========
REV.MD.LAST:
*===========
      PRO.AMT = R.NEW.LAST(TF.DR.PROV.AMT.REL)
      GOSUB DO.EXCH

      MD.REC(MD.DEA.OUTS.PROV.AMT) += DEAL.CCY.AMT
      IF LIMIT.UPD THEN
         IF LIMIT.WITH.PROV THEN
            MD.REC(MD.DEA.LIMIT.AMOUNT) -= DEAL.CCY.AMT
         END
      END
      MD.PROV.REC<MD.PRO.OUTS.PROV.AMOUNT> += R.NEW.LAST(TF.DR.PROV.AMT.REL)
      MD.REC(MD.DEA.AUTO.EXPIRY) = 'NO'
      MD.REC(MD.DEA.DR.REFERENCE) = ''

      RETURN

*==========
REV.MD.OLD:
*==========

      PRO.AMT = R.OLD(TF.DR.PROV.AMT.REL)
      GOSUB DO.EXCH
      MD.REC(MD.DEA.OUTS.PROV.AMT) += DEAL.CCY.AMT
      IF LIMIT.UPD THEN
         IF LIMIT.WITH.PROV THEN
            MD.REC(MD.DEA.LIMIT.AMOUNT) -= DEAL.CCY.AMT
         END
      END
      MD.PROV.REC<MD.PRO.OUTS.PROV.AMOUNT> += R.OLD(TF.DR.PROV.AMT.REL)
      MD.REC(MD.DEA.AUTO.EXPIRY) = 'NO'
      MD.REC(MD.DEA.DR.REFERENCE) = ''

      RETURN

*==========
REV.MD.NEW:
*==========

      PRO.AMT = R.NEW(TF.DR.PROV.AMT.REL)
      GOSUB DO.EXCH
      MD.REC(MD.DEA.OUTS.PROV.AMT) += DEAL.CCY.AMT
      IF LIMIT.UPD THEN
         IF LIMIT.WITH.PROV THEN
            MD.REC(MD.DEA.LIMIT.AMOUNT) -= DEAL.CCY.AMT
         END
      END
      MD.PROV.REC<MD.PRO.OUTS.PROV.AMOUNT> += R.NEW(TF.DR.PROV.AMT.REL)
      MD.REC(MD.DEA.AUTO.EXPIRY) = 'NO'
      MD.REC(MD.DEA.DR.REFERENCE) = ''

      RETURN

*==========
UPD.MD.OLD:
*==========

      PRO.AMT = R.OLD(TF.DR.PROV.AMT.REL)
      GOSUB DO.EXCH
      MD.REC(MD.DEA.OUTS.PROV.AMT) -= DEAL.CCY.AMT
      IF LIMIT.UPD THEN
         IF LIMIT.WITH.PROV THEN
            MD.REC(MD.DEA.LIMIT.AMOUNT) += DEAL.CCY.AMT
         END
      END
      MD.PROV.REC<MD.PRO.OUTS.PROV.AMOUNT> -= R.OLD(TF.DR.PROV.AMT.REL)

      MD.REC(MD.DEA.AUTO.EXPIRY) = 'YES'
      MD.REC(MD.DEA.DR.REFERENCE) = ID.NEW
      RETURN

*==========
UPD.REV.MD:
*==========

      PRO.AMT = R.NEW(TF.DR.PROV.AMT.REL)
      GOSUB DO.EXCH
      MD.REC(MD.DEA.OUTS.PROV.AMT) -= DEAL.CCY.AMT
      IF LIMIT.UPD THEN
         IF LIMIT.WITH.PROV THEN
            MD.REC(MD.DEA.LIMIT.AMOUNT) += DEAL.CCY.AMT
         END
      END
      MD.PROV.REC<MD.PRO.OUTS.PROV.AMOUNT> -= R.NEW(TF.DR.PROV.AMT.REL)
      MD.REC(MD.DEA.AUTO.EXPIRY) = 'YES'
      MD.REC(MD.DEA.DR.REFERENCE) = ID.NEW

      RETURN

*--------------------------------------------------------------------
*=======
DO.EXCH:
*=======

      DEAL.CCY = MD.REC(MD.DEA.CURRENCY)
      DEAL.CCY.AMT = ''
      PRO.CCY = ''
      PRO.CCY = MD.PROV.REC<MD.PRO.OUTS.PROV.CURRENCY>
      XRATE = ''
      CALL EXCHRATE('1',PRO.CCY,PRO.AMT,DEAL.CCY,DEAL.CCY.AMT,'',XRATE,
         '','',RET.CODE)
      RETURN
   END
