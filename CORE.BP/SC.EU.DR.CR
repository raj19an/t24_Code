*-----------------------------------------------------------------------------
* <Rating>-4</Rating>
*-----------------------------------------------------------------------------
* Version n dd/mm/yy  GLOBUS Release No. 200512 09/12/05
*************************************************
      SUBROUTINE SC.EU.DR.CR(YID,YREC,YDATA,YRET)
**************************************************
* This is a mapping routine attached in the mapping Record
* SEC.TRADE*EU.TXN.BASE. This routine returns the value CREDIT/DEBIT
* based on the transaction whether it is a BUY or a SALE deal.

* 24/12/04 - EN_10002391
*            New Program
*
* 22/02/05 - BG_100008103
*            Entitlement Changes & Bug fixes
*
******************************************************

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.SECURITY.TRANS
$INSERT I_F.SC.TRANS.TYPE
$INSERT I_F.ENTITLEMENT

      YRET = FIELD(YID,".",1)
      ID.CNT = COUNT(YID,'.')

      IF YRET[1,6] = "DIARSC" AND ID.CNT GT 1 THEN
         YRET = "DEBIT"                  ; *This means that the current transaction is a CASH event.
      END ELSE
*    IF ID.CNT GT 1 THEN
*       TRANS.TYPE = YREC<SC.ENT.TRANS.TYPE>
*  END ELSE
         TRANS.TYPE = YREC<SC.SCT.TRANS.TYPE>
* END
         TRANS.KEY="" ; CR.CODE = "" ; DR.CODE = ""
         CALL DBR("SC.TRA.CODE":FM:1,TRANS.TYPE,SC.TRANS.TYPE.ID)
         CALL F.READ('F.SC.TRANS.TYPE',SC.TRANS.TYPE.ID,R.SC.TRANS.TYPE,F.SC.TRANS.TYPE,ER)
         IF ER THEN
            ER = ''
         END ELSE
            IF TRANS.TYPE = R.SC.TRANS.TYPE<SC.TRN.SECURITY.DR.CODE> THEN
               YRET = 'DEBIT'
            END
            IF TRANS.TYPE = R.SC.TRANS.TYPE<SC.TRN.SECURITY.CR.CODE> THEN
               YRET = 'CREDIT'
            END
         END
      END
      RETURN
   END
