* Version 2 22/05/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>256</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CUSTOMER.AL.POS.MD(CUSTOMER.ID,ASSET.LIABILITY,TYPE,CURRENCY,BALANCE,UNPLEDGED,PLEDGED)
*
*     CUSTOMER ASSET/LIABILITY POSITION (CONTINGENT A/L'S)
*     ====================================================
*
*     RepGen/Enquiry subroutine to return miscellaneous deal/collateral
*     details for customer position reporting.
*
*     IN
*     --
*     CUSTOMER ID     = customer id
*     ASSET.LIABILITY = 'A' = assets only
*                       'L' = liabilities only
*                      else = net
*     TYPE            = category or range of categories
*     CURRENCY        = currency of figures requested
*
*     OUT
*     ---
*     BALANCE         = principal contract amount
*     UNPLEDGED       = principal if not collateral
*     PLEDGED         = principal if collateral, with margin
*
************************************************************************************
*                           M O D I F I C A T I O N S                              *
************************************************************************************
*
* 07-05-10 - Defect: 35146
*            READ is converted into F.READ
*
************************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.COLLATERAL
    $INSERT I_F.COMPANY
    $INSERT I_F.MD.DEAL
*

    FN.MD.DEAL = ''
    F.MD.DEAL = ''
    CALL OPF(FN.MD.DEAL, F.MD.DEAL)

    FN.MD.CUSTOMER = ''
    F.MD.CUSTOMER = ''
    CALL OPF(FN.MD.CUSTOMER, F.MD.CUSTOMER)

    FN.COLLATERAL = ''
    F.COLLATERAL = ''
    CALL OPF(FN.COLLATERAL, F.COLLATERAL)

    FN.COMPANY = ''
    F.COMPANY = ''
    CALL OPF(FN.COMPANY, F.COMPANY)

    MD.DEAL.CURRENCIES=''; COLLATERAL.CURRENCIES=''
    BALANCES=''; UNPLEDGEDS=''; PLEDGEDS=''
    BALANCE=''; UNPLEDGED=''; PLEDGED=''
    ER=''
*
*=====MAIN CONTROL========================================================
*
    CALL F.READ(FN.MD.CUSTOMER, CUSTOMER.ID, MD.CUSTOMER, F.MD.CUSTOMER, MD.CUST.ERR)
    IF MD.CUST.ERR EQ '' THEN
        GOSUB MD.DEAL.ID
        GOSUB CURRENCY.TOTAL
    END
    RETURN
*
*-----MD DEAL ID----------------------------------------------------------
*
MD.DEAL.ID:
    COMPANY.ID=''
    LOOP
        REMOVE MD.DEAL.ID FROM MD.CUSTOMER SETTING MD.CUSTOMER.REMOVE
        GOSUB MD.DEAL
    WHILE MD.CUSTOMER.REMOVE DO
    REPEAT
    RETURN
*
*-----MD DEAL-------------------------------------------------------------
*
MD.DEAL:
    CALL F.READ(FN.MD.DEAL, MD.DEAL.ID, MD.DEAL, F.MD.DEAL, MD.DEAL.ERR)
    IF MD.DEAL.ERR EQ '' THEN
        IF TYPE#'' THEN GOSUB TYPE ELSE
        GOSUB CONTRACT.TYPE
    END
    END
    RETURN
*
*-----TYPE----------------------------------------------------------------
*
TYPE:
    CATEGORY=MD.DEAL<MD.DEA.CATEGORY>
    CONVERT ',' TO FM IN TYPE
    LOOP
        REMOVE OK FROM TYPE SETTING REMOVE$
        IF OK#CATEGORY THEN
            IF OK MATCHES '5N"-"5N' THEN
                IF CATEGORY GE FIELD(OK,'-',1) AND CATEGORY LE FIELD(OK,'-',2) THEN
                    GOSUB CONTRACT.TYPE
                    REMOVE$=0
                END
            END
        END ELSE
            GOSUB CONTRACT.TYPE
            REMOVE$=0
        END
    WHILE REMOVE$ DO
    REPEAT
    RETURN
*
*-----CONTRACT TYPE-------------------------------------------------------
*
CONTRACT.TYPE:
    CONTRACT.TYPE=MD.DEAL<MD.DEA.CONTRACT.TYPE>
    MD.DEAL.CURRENCY=MD.DEAL<MD.DEA.CURRENCY>
    BALANCE=MD.DEAL<MD.DEA.PRINCIPAL.AMOUNT>
    IF CONTRACT.TYPE='CA' OR CONTRACT.TYPE='MA' THEN
        IF ASSET.LIABILITY#'L' THEN
            GOSUB APPLICATION.COLLATERAL
            IF SEC.ACC.MASTER.ID='' OR SC.POS.ASSET.ID#'' THEN
                IF COLLATERAL.ID#'' THEN
                    GOSUB COLLATERAL
                    UNPLEDGED=0
                END ELSE
                    UNPLEDGED=BALANCE
                END
                GOSUB ASSET
            END                         ;* else link is at portfolio level and ignored
        END
    END ELSE
        IF ASSET.LIABILITY#'A' THEN
            GOSUB LIABILITY
        END
    END
    RETURN
*
*-----ASSET---------------------------------------------------------------
*
ASSET:
    LOCATE MD.DEAL.CURRENCY IN MD.DEAL.CURRENCIES<1> SETTING A$ THEN
        BALANCES<A$>=BALANCES<A$>+BALANCE
        UNPLEDGEDS<A$>=UNPLEDGEDS<A$>+UNPLEDGED
    END ELSE
        MD.DEAL.CURRENCIES<A$>=MD.DEAL.CURRENCY
        BALANCES<A$>=BALANCE
        UNPLEDGEDS<A$>=UNPLEDGED
    END
    RETURN
*
*-----LIABILITY-----------------------------------------------------------
*
LIABILITY:
    LOCATE MD.DEAL.CURRENCY IN MD.DEAL.CURRENCIES<1> SETTING A$ THEN
        BALANCES<A$>=BALANCES<A$>+BALANCE
    END ELSE
        MD.DEAL.CURRENCIES<A$>=MD.DEAL.CURRENCY
        BALANCES<A$>=BALANCE
    END
    RETURN
*
*-----APPLICATION COLLATERAL----------------------------------------------
*
APPLICATION.COLLATERAL:
    IF MD.DEAL<MD.DEA.CO.CODE>#COMPANY.ID THEN
        COMPANY.ID=MD.DEAL<MD.DEA.CO.CODE>
        CALL F.READ(FN.COMPANY, COMPANY.ID, REC.COMPANY, F.COMPANY, COM.ERR)
        IF COM.ERR THEN
            COMPANY = ''
        END ELSE
            COMPANY = REC.COMPANY<EB.COM.MNEMONIC>
        END
    END
    SEC.ACC.MASTER.ID=''; SC.POS.ASSET.ID=''; COLLATERAL.ID=''
    CALL CO.APPLICATION.COLLATERAL('MD',MD.DEAL.ID,COMPANY,'','',SEC.ACC.MASTER.ID,'',SC.POS.ASSET.ID,COLLATERAL.ID,ER) ; ER=''
    RETURN
*
*-----COLLATERAL----------------------------------------------------------
*
COLLATERAL:
    CALL F.READ(FN.COLLATERAL, COLLATERAL.ID, COLLATERAL, F.COLLATERAL, COLL.ERR)
    IF COLL.ERR EQ '' THEN
        IF COLLATERAL<COLL.STATUS>='CUR' THEN
            PLEDGED=COLLATERAL<COLL.EXECUTION.VALUE>-COLLATERAL<COLL.THIRD.PARTY.VALUE> ; IF PLEDGED LT 0 THEN PLEDGED=0
        COLLATERAL.CURRENCY=COLLATERAL<COLL.CURRENCY>
        LOCATE COLLATERAL.CURRENCY IN COLLATERAL.CURRENCIES<1> SETTING A$ THEN
            PLEDGEDS<A$>=PLEDGEDS<A$>+PLEDGED
        END ELSE
            COLLATERAL.CURRENCIES<A$>=COLLATERAL.CURRENCY
            PLEDGEDS<A$>=PLEDGED
        END
    END
    END
    RETURN
*
*-----CURRENCY TOTAL------------------------------------------------------
*
CURRENCY.TOTAL:
    CALL CO.CURRENCY.TOTAL(MD.DEAL.CURRENCIES,BALANCES,CURRENCY,BALANCE)
    CALL CO.CURRENCY.TOTAL(MD.DEAL.CURRENCIES,UNPLEDGEDS,CURRENCY,UNPLEDGED)
    CALL CO.CURRENCY.TOTAL(COLLATERAL.CURRENCIES,PLEDGEDS,CURRENCY,PLEDGED)
    RETURN
    END

