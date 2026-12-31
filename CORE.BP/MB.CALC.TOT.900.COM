*
*---------------------------------------------------------------------------------
* <Rating>-23</Rating>
*---------------------------------------------------------------------------------
    SUBROUTINE MB.CALC.TOT.900.COM(MAT R.HANDOFF,ERR.MSG)
*---------------------------------------------------------------------------------
* Modification History
* 06/11/08       -   BG_100020342
*                    Mb Routine Standardisation
* 25/03/11       -   Task 178869
*                    R.HANDOFF (9) are initialised at the beginning of the routine
*---------------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DRAWINGS

    GOSUB INITIALISE
    GOSUB PROCESS

    RETURN

INITIALISE:

    V_TEMP.CNTR = 1
    R.HANDOFF(9)<1> = ''
    R.HANDOFF(9)<2> = ''
    R.HANDOFF(9)<3> = ''

    TOTAL.VAL = ''

    RETURN

PROCESS:
* Total amount from all the accounts and also each account with the corresponding amount are
* stored in the 9th array of R.HANDOFF

    V_TEMP.CNTR = 1
    FOR CNT = 1  TO DCOUNT(R.HANDOFF(1)<TF.DR.CHARGE.ACCOUNT>,VM)     ;*for each of the charge account in R.HANDOFF record
        IF R.HANDOFF(7)<151> EQ R.HANDOFF(1)<TF.DR.CHARGE.ACCOUNT,CNT> AND R.HANDOFF(1)<TF.DR.CHARGE.STATUS,CNT> = 2 THEN
            TOTAL.VAL  += R.HANDOFF(1)<TF.DR.CHARGE.ACC.AMT,CNT>
            R.HANDOFF(9)<2,V_TEMP.CNTR> = R.HANDOFF(1)<TF.DR.CHARGE.ACC.AMT,CNT>
            R.HANDOFF(9)<3,V_TEMP.CNTR> = R.HANDOFF(1)<TF.DR.CHARGE.ACCOUNT,CNT>
            V_TEMP.CNTR +=1
        END
    NEXT CNT
    R.HANDOFF(9)<1> = TOTAL.VAL

    RETURN
END

