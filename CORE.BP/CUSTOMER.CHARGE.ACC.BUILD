* Version 15 07/06/01  GLOBUS Release No. G13.0.00 26/06/02
*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CUSTOMER.CHARGE.ACC.BUILD(YCUSCHG)
*
*==========
* Routine to build customer charge account key only file for customer charge pmts job
*==========
*
*
*==========
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_CUSTOMER.CHARGE.ACC.BUILD.COMMON
    $INSERT I_F.CUSTOMER.CHARGE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.COMPANY

*******************************************************************************************
*
* Read record from Customer charge file
*
    CALL F.READ(FN.CUSTOMER.CHARGE,YCUSCHG,R.CUSTOMER.CHARGE,F.CUSTOMER.CHARGE,ER)

    IF R.CUSTOMER.CHARGE<EB.CCH.CHARGE.FREQ> = "" THEN
        RETURN      ;* No charge to process
    END

*
    NO.CHG.ACCS = DCOUNT(R.CUSTOMER.CHARGE<EB.CCH.DEBIT.ACCOUNT>,@VM)

    FOR ZZ = 1 TO NO.CHG.ACCS

        ACCT.NO = R.CUSTOMER.CHARGE<EB.CCH.DEBIT.ACCOUNT,ZZ>

        CALL F.READ(FN.ACCOUNT, ACCT.NO, R.ACCT, F.ACCOUNT, ETEXT)


        ACCT.CO.CODE = R.ACCT<AC.CO.CODE>
        CALL CACHE.READ("F.COMPANY",ACCT.CO.CODE,R.COMP,ER)
        IF ER THEN
            CONTINUE
        END
        LEAD.COMPANY = R.COMP<EB.COM.FINANCIAL.COM>

        NEXT.DATE = R.CUSTOMER.CHARGE<EB.CCH.CHARGE.FREQ,ZZ>[1,8]

        CCA.ID = LEAD.COMPANY:"*":ACCT.NO:"*":NEXT.DATE:"*":YCUSCHG

        CALL F.WRITE(FN.CUSTOMER.CHARGE.ACCOUNT,CCA.ID,"")

    NEXT ZZ

    RETURN

END

