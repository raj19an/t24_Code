* Version 7 31/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>101</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE CUSTOMER.AL.POS.LD(CUSTOMER.ID,ASSET.LIABILITY,TYPE,CURRENCY,BALANCE,UNPLEDGED,PLEDGED)
*
*     CUSTOMER ASSET/LIABILITY POSITION (LOANS & DEPOSITS)
*     ====================================================
*
*     RepGen/Enquiry subroutine to return loan or deposit/collateral
*     details for customer position reporting.
*
*     IN
*     --
*     CUSTOMER ID     = customer id
*     ASSET.LIABILITY = 'A' = assets only
*                       'L' = liabilities only
*                      else = net
*     TYPE            = range or list of categories
*     CURRENCY        = currency of figures requested
*
*     OUT
*     ---
*     BALANCE         = principal contract amount
*     UNPLEDGED       = principal if not collateral
*     PLEDGED         = principal if collateral, with margin
*************************************************************************************
* Modification History
*
* 10/05/10 - Enchancement 47046 // Task  47628
*            Change READ and READV to F.READ
* 
**************************************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.COLLATERAL
$INSERT I_F.COMPANY
$INSERT I_F.LD.LOANS.AND.DEPOSITS
*
      FN.LD.LOANS.AND.DEPOSITS = 'F.LD.LOANS.AND.DEPOSITS'
      F.LD.LOANS.AND.DEPOSITS=''
      CALL OPF(FN.LD.LOANS.AND.DEPOSITS,F.LD.LOANS.AND.DEPOSITS)
      
      FN.LMM.CUSTOMER = 'F.LMM.CUSTOMER'
      F.LMM.CUSTOMER=''
      CALL OPF(FN.LMM.CUSTOMER,F.LMM.CUSTOMER)
      
      FN.COLLATERAL='F.COLLATERAL'
      F.COLLATERAL = ''
      CALL OPF(FN.COLLATERAL,F.COLLATERAL)
      
      FN.COMPANY = 'F.COMPANY'
      F.COMPANY=''
      CALL OPF(FN.COMPANY,F.COMPANY)
      
      LD.LOANS.AND.DEPOSITS.CURRENCIES=''
      COLLATERAL.CURRENCIES=''
      BALANCES=''
      UNPLEDGEDS=''
      PLEDGEDS=''
      BALANCE='' 
      UNPLEDGED=''
      PLEDGED=''
      ER=''
      
*
*-----TYPE----------------------------------------------------------------
*
      CONVERT ';=,' TO FM:VM:SM IN TYPE
*
*=====MAIN CONTROL========================================================
*
      R.LMM.CUSTOMER = ''
      CALL F.READ(FN.LMM.CUSTOMER,CUSTOMER.ID,R.LMM.CUSTOMER,F.LMM.CUSTOMER,ERR)
      IF R.LMM.CUSTOMER THEN
         GOSUB LD.LOANS.AND.DEPOSITS.ID
         GOSUB CURRENCY.TOTAL
      END
      RETURN
*
*-----LD LOANS AND DEPOSITS ID--------------------------------------------
*
LD.LOANS.AND.DEPOSITS.ID: 
      COMPANY.ID=''
      LOOP
         REMOVE LD.LOANS.AND.DEPOSITS.ID FROM R.LMM.CUSTOMER SETTING LMM.CUSTOMER.REMOVE
      WHILE LD.LOANS.AND.DEPOSITS.ID[1,2]='LD' DO
         GOSUB LD.LOANS.AND.DEPOSITS
      WHILE LMM.CUSTOMER.REMOVE DO
      REPEAT
      RETURN
*
*-----LD LOANS AND DEPOSITS-----------------------------------------------
*
LD.LOANS.AND.DEPOSITS: 
      R.LD.LOANS.AND.DEPOSITS = ''
      CALL F.READ(FN.LD.LOANS.AND.DEPOSITS,LD.LOANS.AND.DEPOSITS.ID,R.LD.LOANS.AND.DEPOSITS,F.LD.LOANS.AND.DEPOSITS,ERR)
      IF R.LD.LOANS.AND.DEPOSITS THEN
         CATEGORY=R.LD.LOANS.AND.DEPOSITS<LD.CATEGORY>
         IF TYPE#'' THEN GOSUB TYPE ELSE
            GOSUB CATEGORY
         END
      END
      RETURN
*
*-----TYPE----------------------------------------------------------------
*
TYPE: 
      TYPE1=TYPE<1> ; TYPE2=TYPE<2>
      GOSUB TYPE.I
      RETURN
*
*-----TYPE (PART I)-------------------------------------------------------
*
TYPE.I: 
      LOOP
         REMOVE OK FROM TYPE1 SETTING REMOVE$
         IF OK#CATEGORY THEN
            IF OK MATCHES '5N"-"5N' THEN
               IF CATEGORY GE FIELD(OK,'-',1) AND CATEGORY LE FIELD(OK,'-',2) THEN
                  GOSUB TYPE.II
                  REMOVE$=0
               END
            END
         END ELSE
            GOSUB TYPE.II
            REMOVE$=0
         END
      WHILE REMOVE$ DO
      REPEAT
      RETURN
*
*-----TYPE (PART II)------------------------------------------------------
*
TYPE.II: 
      IF TYPE2#'' THEN
         TYPE2.1=TYPE2<1,1> ; TYPE2.2=TYPE2<1,2>
         LOCAL.REF=R.LD.LOANS.AND.DEPOSITS<FIELD(TYPE2.1,'.',1),FIELD(TYPE2.1,'.',2)>
         LOOP
            REMOVE OK FROM TYPE2.2 SETTING REMOVE$
            IF OK#LOCAL.REF THEN
               IF OK MATCHES '..."-"...' THEN
                  IF LOCAL.REF GE FIELD(OK,'-',1) AND LOCAL.REF LE FIELD(OK,'-',2) THEN
                     GOSUB CATEGORY
                     REMOVE$=0
                  END
               END
            END ELSE
               GOSUB CATEGORY
               REMOVE$=0
            END
         WHILE REMOVE$ DO
         REPEAT
      END ELSE
         GOSUB CATEGORY
      END
      RETURN
* 25-6-93 NEIL HUTTON
*
*-----CATEGORY------------------------------------------------------------
*
CATEGORY: 
      LD.LOANS.AND.DEPOSITS.CURRENCY=R.LD.LOANS.AND.DEPOSITS<LD.CURRENCY>
      BALANCE=R.LD.LOANS.AND.DEPOSITS<LD.AMOUNT>
      BEGIN CASE
         CASE CATEGORY LT 21050
            GOSUB DEPOSIT
         CASE CATEGORY LT 21095
            GOSUB LOAN
         CASE 1                         ;* contingent
            GOSUB DEPOSIT
            GOSUB LOAN
      END CASE
      RETURN
*
*-----DEPOSIT-------------------------------------------------------------
*
DEPOSIT: 
      IF ASSET.LIABILITY#'L' THEN
         GOSUB APPLICATION.COLLATERAL
         IF COLLATERAL.ID#'' THEN
            IF SC.POS.ASSET.ID#'' THEN
               CALL CUSTOMER.AL.POS.ASSET(LD.LOANS.AND.DEPOSITS.ID,SC.POS.ASSET.ID,COLLATERAL.CURRENCY,PLEDGED)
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
      RETURN
*
*-----LOAN----------------------------------------------------------------
*
LOAN: 
      IF ASSET.LIABILITY#'A' THEN
         GOSUB LIABILITY
      END
      RETURN
* 25-6-93 NEIL HUTTON
*
*-----ASSET---------------------------------------------------------------
*
ASSET: 
      LOCATE LD.LOANS.AND.DEPOSITS.CURRENCY IN LD.LOANS.AND.DEPOSITS.CURRENCIES<1> SETTING A$ THEN
         BALANCES<A$>=BALANCES<A$>+BALANCE
         UNPLEDGEDS<A$>=UNPLEDGEDS<A$>+UNPLEDGED
      END ELSE
         LD.LOANS.AND.DEPOSITS.CURRENCIES<A$>=LD.LOANS.AND.DEPOSITS.CURRENCY
         BALANCES<A$>=BALANCE
         UNPLEDGEDS<A$>=UNPLEDGED
      END
      RETURN
*
*-----LIABILITY-----------------------------------------------------------
*
LIABILITY: 
      LOCATE LD.LOANS.AND.DEPOSITS.CURRENCY IN LD.LOANS.AND.DEPOSITS.CURRENCIES<1> SETTING A$ THEN
         BALANCES<A$>=BALANCES<A$>+BALANCE
      END ELSE
         LD.LOANS.AND.DEPOSITS.CURRENCIES<A$>=LD.LOANS.AND.DEPOSITS.CURRENCY
         BALANCES<A$>=BALANCE
      END
      RETURN
*
*-----APPLICATION COLLATERAL----------------------------------------------
*
APPLICATION.COLLATERAL: 
      COMPANY.REC= ''
      IF R.LD.LOANS.AND.DEPOSITS<LD.CO.CODE>#COMPANY.ID THEN
         COMPANY.ID=R.LD.LOANS.AND.DEPOSITS<LD.CO.CODE>
         CALL F.READ(FN.COMPANY,COMPANY.ID,COMPANY.REC,F.COMPANY,ERR)
         COMPANY = COMPANY.REC<EB.COM.MNEMONIC>
      END
      SEC.ACC.MASTER.ID=''
      SC.POS.ASSET.ID=''
      COLLATERAL.ID=''
      CALL CO.APPLICATION.COLLATERAL('LD',LD.LOANS.AND.DEPOSITS.ID,COMPANY,'','',SEC.ACC.MASTER.ID,'',SC.POS.ASSET.ID,COLLATERAL.ID,ER) ; ER=''
      RETURN
*
*-----COLLATERAL----------------------------------------------------------
*
COLLATERAL: 
      R.COLLATERAL = ''
      CALL F.READ(FN.COLLATERAL,COLLATERAL.ID,R.COLLATERAL,F.COLLATERAL,ERR)
      IF R.COLLATERAL THEN
         IF R.COLLATERAL<COLL.STATUS>='CUR' THEN
            PLEDGED=R.COLLATERAL<COLL.EXECUTION.VALUE>-R.COLLATERAL<COLL.THIRD.PARTY.VALUE> 
             IF PLEDGED LT 0 THEN 
               PLEDGED=0
             END  
            COLLATERAL.CURRENCY=R.COLLATERAL<COLL.CURRENCY>
            GOSUB COLLATERAL.CURRENCY
         END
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
      CALL CO.CURRENCY.TOTAL(LD.LOANS.AND.DEPOSITS.CURRENCIES,BALANCES,CURRENCY,BALANCE)
      CALL CO.CURRENCY.TOTAL(LD.LOANS.AND.DEPOSITS.CURRENCIES,UNPLEDGEDS,CURRENCY,UNPLEDGED)
      CALL CO.CURRENCY.TOTAL(COLLATERAL.CURRENCIES,PLEDGEDS,CURRENCY,PLEDGED)
      RETURN
   END

