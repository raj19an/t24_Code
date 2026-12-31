* Version 7 15/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>297</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CUSTOMER.AL.POS.MM(CUSTOMER.ID,ASSET.LIABILITY,TYPE,CURRENCY,BALANCE,UNPLEDGED,PLEDGED)
*
*     CUSTOMER ASSET/LIABILITY POSITION (MONEY MARKET)
*     ================================================
*
*     RepGen/Enquiry subroutine to return money market/collateral details
*     for customer position reporting.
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
*     UNPLEDGED       = principal if not collateral
*     PLEDGED         = principal if collateral, with margin
*
*-----------------------------------------------------------------------------
* Modification history
*
* 29/04/10 Defect 35148 / Task 44918
*          READ and READV replaced with F.READ and F.READV. 
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.COLLATERAL
$INSERT I_F.COMPANY
$INSERT I_F.MM.MONEY.MARKET
*
    GOSUB INITIALISE
    GOSUB PROCESS
    RETURN
*
*-----INITIALISE------------------------------------------------------------
*
INITIALISE:      
      F.MM.MONEY.MARKET=''; CALL OPF('F.MM.MONEY.MARKET',F.MM.MONEY.MARKET)
      F.LMM.CUSTOMER=''; CALL OPF('F.LMM.CUSTOMER',F.LMM.CUSTOMER)
      F.COLLATERAL=''; CALL OPF('F.COLLATERAL',F.COLLATERAL)
      F.COMPANY=''; CALL OPF('F.COMPANY',F.COMPANY)
      MM.MONEY.MARKET.CURRENCIES=''; COLLATERAL.CURRENCIES=''
      BALANCES=''; UNPLEDGEDS=''; PLEDGEDS=''
      BALANCE=''; UNPLEDGED=''; PLEDGED=''
      ER=''
      RETURN
*
*=====MAIN CONTROL========================================================
*
PROCESS:
      CALL F.READ('F.LMM.CUSTOMER',CUSTOMER.ID,LMM.CUSTOMER,F.LMM.CUSTOMER,LMM.CUS.ERR)
      IF NOT(LMM.CUS.ERR) THEN 
         GOSUB MM.MONEY.MARKET.ID
         GOSUB CURRENCY.TOTAL
      END
      RETURN
*
*-----MM MONEY MARKET ID--------------------------------------------------
*
MM.MONEY.MARKET.ID: 
      COMPANY.ID=''
      LOOP
         REMOVE MM.MONEY.MARKET.ID FROM LMM.CUSTOMER SETTING LMM.CUSTOMER.REMOVE
         IF MM.MONEY.MARKET.ID[1,2]='MM' THEN GOSUB MM.MONEY.MARKET
      WHILE LMM.CUSTOMER.REMOVE DO
      REPEAT
      RETURN
*
*-----MM MONEY MARKET-----------------------------------------------------
*
MM.MONEY.MARKET: 
      CALL F.READ('F.MM.MONEY.MARKET',MM.MONEY.MARKET.ID,MM.MONEY.MARKET,F.MM.MONEY.MARKET,MM.ERR)
      IF NOT(MM.ERR) THEN
         MM.MONEY.MARKET.CURRENCY=MM.MONEY.MARKET<MM.CURRENCY>
         CATEGORY=MM.MONEY.MARKET<MM.CATEGORY>
         BALANCE=MM.MONEY.MARKET<MM.PRINCIPAL>
         IF CATEGORY LT 21050 THEN
            IF ASSET.LIABILITY#'L' THEN
               GOSUB APPLICATION.COLLATERAL
               IF COLLATERAL.ID#'' THEN
                  IF SC.POS.ASSET.ID#'' THEN
                     CALL CUSTOMER.AL.POS.ASSET(MM.MONEY.MARKET.ID,SC.POS.ASSET.ID,COLLATERAL.CURRENCY,PLEDGED)
                     GOSUB COLLATERAL.CURRENCY
                  END ELSE
                     GOSUB COLLATERAL
                  END
                  UNPLEDGED=0
               END ELSE
                  UNPLEDGED=BALANCE
               END
               GOSUB ASSET
            END
         END ELSE
            IF ASSET.LIABILITY#'A' THEN
               GOSUB LIABILITY
            END
         END
      END
      RETURN
*
*-----ASSET---------------------------------------------------------------
*
ASSET: 
      LOCATE MM.MONEY.MARKET.CURRENCY IN MM.MONEY.MARKET.CURRENCIES<1> SETTING A$ THEN
         BALANCES<A$>=BALANCES<A$>+BALANCE
         UNPLEDGEDS<A$>=UNPLEDGEDS<A$>+UNPLEDGED
      END ELSE
         MM.MONEY.MARKET.CURRENCIES<A$>=MM.MONEY.MARKET.CURRENCY
         BALANCES<A$>=BALANCE
         UNPLEDGEDS<A$>=UNPLEDGED
      END
      RETURN
*
*-----LIABILITY-----------------------------------------------------------
*
LIABILITY: 
      LOCATE MM.MONEY.MARKET.CURRENCY IN MM.MONEY.MARKET.CURRENCIES<1> SETTING A$ THEN
         BALANCES<A$>=BALANCES<A$>+BALANCE
      END ELSE
         MM.MONEY.MARKET.CURRENCIES<A$>=MM.MONEY.MARKET.CURRENCY
         BALANCES<A$>=BALANCE
      END
      RETURN
*
*-----APPLICATION COLLATERAL----------------------------------------------
*
APPLICATION.COLLATERAL: 
      IF MM.MONEY.MARKET<MM.CO.CODE>#COMPANY.ID THEN
         COMPANY.ID=MM.MONEY.MARKET<MM.CO.CODE>
         CALL F.READV('F.COMPANY',COMPANY.ID,COMPANY,EB.COM.MNEMONIC,F.COMPANY,COMP.ERR)
         IF COMP.ERR THEN
            COMPANY = ''
         END         
      END
      SEC.ACC.MASTER.ID=''; SC.POS.ASSET.ID=''; COLLATERAL.ID=''
      CALL CO.APPLICATION.COLLATERAL('MM',MM.MONEY.MARKET.ID,COMPANY,SEC.ACC.MASTER.ID,'',SEC.ACC.MASTER.ID,'','',COLLATERAL.ID,ER) ; ER=''
      RETURN
*
*-----COLLATERAL----------------------------------------------------------
*
COLLATERAL: 
      CALL F.READ('F.COLLATERAL',COLLATERAL.ID,COLLATERAL,F.COLLATERAL,COLL.ERR)
      IF NOT(COLL.ERR) AND COLLATERAL<COLL.STATUS>='CUR' THEN
         PLEDGED=COLLATERAL<COLL.EXECUTION.VALUE>-COLLATERAL<COLL.THIRD.PARTY.VALUE> ; IF PLEDGED LT 0 THEN PLEDGED=0
         COLLATERAL.CURRENCY=COLLATERAL<COLL.CURRENCY>
         GOSUB COLLATERAL.CURRENCY
      END
      RETURN
*
*-----COLLATERAL CURRENCY-------------------------------------------------
*
COLLATERAL.CURRENCY: 
      LOCATE COLLATERAL.CURRENCY IN COLLATERAL.CURRENCIES<1> SETTING A$ THEN
         PLEDGEDS<A$>=PLEDGEDS<A$>+PLEDGED
      END ELSE
         COLLATERAL.CURRENCIES<A$>=COLLATERAL.CURRENCY
         PLEDGEDS<A$>=PLEDGED
      END
      RETURN
*
*-----CURRENCY TOTAL------------------------------------------------------
*
CURRENCY.TOTAL: 
      CALL CO.CURRENCY.TOTAL(MM.MONEY.MARKET.CURRENCIES,BALANCES,CURRENCY,BALANCE)
      CALL CO.CURRENCY.TOTAL(MM.MONEY.MARKET.CURRENCIES,UNPLEDGEDS,CURRENCY,UNPLEDGED)
      CALL CO.CURRENCY.TOTAL(COLLATERAL.CURRENCIES,PLEDGEDS,CURRENCY,PLEDGED)
      RETURN
   END

