* Version 5 02/06/00  GLOBUS Release No. G10.2.01 25/02/00
*-----------------------------------------------------------------------------
* <Rating>59</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CUSTOMER.AL.POS.FX(CUSTOMER.ID,ASSET.LIABILITY,TYPE,CURRENCY,BALANCE,UNPLEDGED,PLEDGED)
*
*     CUSTOMER ASSET/LIABILITY POSITION (FOREIGN EXCHANGE)
*     ====================================================
*
*     RepGen/Enquiry subroutine to return foreign exchange details for
*     customer position reporting.
*
*     IN
*     --
*     CUSTOMER ID     = customer id
*     ASSET.LIABILITY = 'A' = assets only
*                       'L' = liabilities only
*                      else = net
*     TYPE            = not used
*     CURRENCY        = currency of figures requested
*
*     OUT
*     ---
*     BALANCE         = principal contract amount
*     UNPLEDGED       = not used
*     PLEDGED         = not used
*
$INSERT I_COMMON
$INSERT I_EQUATE
*$INSERT I_F.FOREIGN.EXCHANGE
$INSERT I_F.FOREX
*
      F.CUSTOMER.FOREX=''; CALL OPF('F.CUSTOMER.FOREX',F.CUSTOMER.FOREX)
      F.FOREX=''; CALL OPF('F.FOREX',F.FOREX)
      BALANCE=''; UNPLEDGED=''; PLEDGED=''
      CURRENCIES=''; BALANCES=''
      ER=''
*
*=====MAIN CONTROL========================================================
*
      READ CUSTOMER.FOREX FROM F.CUSTOMER.FOREX,CUSTOMER.ID THEN
         GOSUB FOREX.ID ; GOSUB CURRENCY.TOTAL
      END
      RETURN
*
*-----FOREX ID------------------------------------------------------------
*
FOREX.ID: 
      LOOP
         REMOVE FOREX.ID FROM CUSTOMER.FOREX SETTING CUSTOMER.FOREX.REMOVE
         GOSUB FOREX
      WHILE CUSTOMER.FOREX.REMOVE DO
      REPEAT
      RETURN
*
*-----FOREX---------------------------------------------------------------
*
FOREX: 
      READ FOREX FROM F.FOREX,FOREX.ID THEN
         IF FOREX<FX.RECORD.STATUS>#'MAT' THEN
            IF ASSET.LIABILITY#'L' THEN
               IF FOREX<FX.PAY.ACC.POSTED>='' THEN
                  FOREX.CURRENCY=FOREX<FX.CURRENCY.SOLD>
                  BALANCE=FOREX<FX.AMOUNT.SOLD>
                  GOSUB ASSET.LIABILITY
               END
            END
            IF ASSET.LIABILITY#'A' THEN
               IF FOREX<FX.REC.ACC.POSTED>='' THEN
                  FOREX.CURRENCY=FOREX<FX.CURRENCY.BOUGHT>
                  BALANCE=FOREX<FX.AMOUNT.BOUGHT>
                  GOSUB ASSET.LIABILITY
               END
            END
         END
      END
      RETURN
*
*-----ASSET/LIABILITY-----------------------------------------------------
*
ASSET.LIABILITY: 
      LOCATE FOREX.CURRENCY IN CURRENCIES<1> SETTING A$ THEN
         BALANCES<A$>=BALANCES<A$>+BALANCE
      END ELSE
         CURRENCIES<A$>=FOREX.CURRENCY
         BALANCES<A$>=BALANCE
      END
      RETURN
*
*-----CURRENCY TOTAL------------------------------------------------------
*
CURRENCY.TOTAL: 
      CALL CO.CURRENCY.TOTAL(CURRENCIES,BALANCES,CURRENCY,BALANCE)
      RETURN
   END

