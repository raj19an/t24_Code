* Version 5 20/06/01  GLOBUS Release No. G15.0.01 31/08/04
*-----------------------------------------------------------------------------
* <Rating>217</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE GENERIC.CHG.BUILD(ID)
*
* 20/06/05 - EN_10002461
*            Generic charges - move account.gen.chg data into account record, delete account gen chg
* 29/06/05 - BG_100009007
*            R.ACCOUNT.GEN.CHG FOR products was using wrong variable
* 28/08/10 - Task -71627
*            WAIVE.CHARGE changed to WAIVE.ALL.
*
* 21/11/10 - Task 298951
*			 Account record is write with incorrect ID.
*=============================================================================
*             Insert Files
*=============================================================================
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.GROUP.ACCOUNT
    $INSERT I_F.IC.CHARGE
    $INSERT I_F.ACCOUNT.GEN.CHG
    $INSERT I_GENERIC.CHG.BUILD.COMMON
*=============================================================================
*             Main Section
*=============================================================================
    GOSUB INITIALISE
*--- Rebuilding the CONCAT file ACCOUNT.GEN.CHG.
    GOSUB REBUILD.ACCOUNT.GEN.CHG
    RETURN
*=============================================================================
*             Subroutines
*=============================================================================
INITIALISE:
*==========
    R.ACCOUNT = ''
    ACC.ERR = ''
    R.IC.CHARGE = ''
    IC.CHARGE.ERR = ''
    R.ACCOUNT.GEN.CHG = ''
    RETURN
*=============================================================================
REBUILD.ACCOUNT.GEN.CHG:
*=======================
    ERR1 = ''
    CALL F.READ(FN.ACCOUNT.GEN.CHG,ID,R.ACCOUNT.GEN.CHG,F.ACCOUNT.GEN.CHG,ERR1)
    IF R.ACCOUNT.GEN.CHG THEN

        CALL F.READU(FN.ACCOUNT, ID, R.ACCOUNT, F.ACCOUNT, ACC.ERR,"")

        IF R.ACCOUNT THEN
            IC.CHARGE.ID = R.ACCOUNT.GEN.CHG<AC.GEN.IC.CHARGE.ID>

            IF IC.CHARGE.ID[1,1] = "A" THEN       ;* update next cap dates on account record
                CALL F.READ(FN.IC.CHARGE,IC.CHARGE.ID,R.IC.CHARGE,F.IC.CHARGE,CHG.ERR)
                IF R.IC.CHARGE THEN
                    R.ACCOUNT<AC.IC.CHARGE.ID> = IC.CHARGE.ID
                    IF R.IC.CHARGE<IC.CHG.WAIVE.ALL> = 'YES' THEN ;* Update NEXT.CAP.CATE if WAIVE.ALL not set to 'YES'
                        IC.NEXT.CAP.DATE = ''
                    END ELSE
                        NO.OF.PRODUCTS = DCOUNT(R.IC.CHARGE<IC.CHG.IC.CHG.PRODUCT>, VM) 
                        IC.NEXT.CAP.DATE = R.IC.CHARGE<IC.CHG.CHRG.FREQUENCY,1,1>[1,8]
                        FOR P = 1 TO NO.OF.PRODUCTS
                            PROD.CAP.DATE      = R.IC.CHARGE<IC.CHG.CHRG.FREQUENCY,P>[1,8]
                            IF PROD.CAP.DATE < IC.NEXT.CAP.DATE THEN
                                IC.NEXT.CAP.DATE = PROD.CAP.DATE
                            END
                        NEXT P
                    END
                    R.ACCOUNT<AC.IC.NEXT.CAP.DATE> = IC.NEXT.CAP.DATE
                END
            END

            R.ACCOUNT<AC.IC.PRODUCT> = R.ACCOUNT.GEN.CHG<AC.GEN.CHARGE.PRODUCTS>
            R.ACCOUNT<AC.IC.LST.PROD.CAP> = R.ACCOUNT.GEN.CHG<AC.GEN.LAST.CAP.DATE>
            CALL F.WRITE(FN.ACCOUNT,ID,R.ACCOUNT)
        END ELSE
            CALL F.RELEASE(FN.ACCOUNT,ID,F.ACCOUNT)
        END
        CALL F.DELETE(FN.ACCOUNT.GEN.CHG,ID)
    END
*
    RETURN
*=============================================================================
READ.IC.CHARGE:
*==============
    RETURN
END

