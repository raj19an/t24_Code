*-----------------------------------------------------------------------------
* <Rating>-25</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE LD.GET.ONLINE.RPY(REPAY.TYPE, REPAY.AMT, REPAY.TYPE.FLAG, ONLINE.PRIN.RPY.AMT, ONLINE.INT.RPY.AMT, PRIN.POS, INT.POS)
*----------------------------------------------------------------------------
*** <region name= Argument Description>
*** <desc>Description of incoming and outgoing arguments </desc>
*    INCOMING
*    ========
*    REPAY.TYPE     ------>    Online repay types inputted in contract
*
*    REPAY.AMT      ------>    Repay amount for each type
*
*    OUTGOING
*    ========
*    REPAY.TYPE.FLAG ------>   P / PI / PAI
*                              P - Principal Alone
*                              PI - Principal + Interest, inputted as a single component
*                              PAI - Principal + Interest, inputted as a separate components
*
*    ONLINE.PRIN.RPY.AMT ----> Principal Repayment amount
*
*    ONLINE.INT.RPY.AMT  ----> Interest Repayment amount
*
*    PRIN.POS            ----> Principal component position
*
*    INT.POS             ----> Interest component position, in case of PAI
*** </region>
*** <region name= Modification History>
*** <desc>Modification History </desc>
*-----------------------------------------------------------------------------
* 06/12/10 - Enhancement - 109660
*            Task - 109667
*            Interest only repayment - Set the flag REPAY.TYPE.FLAG to 'I'.
*-----------------------------------------------------------------------------
*** </region>

*** <region name= Insert files>
*** <desc>Load common variables</desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
*** </region>

*** <region name= Main Process>
*** <desc>Main process in the routine </desc>

    GOSUB INITIALISE
    GOSUB FIND.TYPES
    RETURN
*** </region>

*** <region name= Initialise>
*** <desc>Initialise variables </desc>

INITIALISE:
*==========
    PRIN.POS = ''
    INT.POS = ''
    REPAY.TYPE.FLAG = ''
    ONLINE.PRIN.RPY.AMT = ''
    ONLINE.INT.RPY.AMT = ''
    RETURN

*** </region>

*** <region name= Get Repay Type>
*** <desc>Find online repay type based on the incoming argument and set REPAY.TYPE.FLAG </desc>
FIND.TYPES:
*===========

    LOCATE 'PI' IN REPAY.TYPE<1,1> SETTING PRIN.POS THEN
        REPAY.TYPE.FLAG = 'PI'
        ONLINE.PRIN.RPY.AMT = REPAY.AMT<1,PRIN.POS>
    END ELSE
        LOCATE 'P' IN REPAY.TYPE<1,1> SETTING PRIN.POS THEN
            REPAY.TYPE.FLAG = 'P'
            ONLINE.PRIN.RPY.AMT = REPAY.AMT<1,PRIN.POS>
            LOCATE 'I' IN REPAY.TYPE<1,1> SETTING INT.POS THEN
                REPAY.TYPE.FLAG = 'PAI'
                ONLINE.INT.RPY.AMT = REPAY.AMT<1,INT.POS>
            END ELSE
                INT.POS = ''
            END
        END ELSE
            PRIN.POS = ''
            LOCATE 'I' IN REPAY.TYPE<1,1> SETTING INT.POS THEN        ;* Interest only repayment
                REPAY.TYPE.FLAG = 'I'
                ONLINE.INT.RPY.AMT = REPAY.AMT<1,INT.POS>
            END ELSE
                INT.POS = ''
            END
        END
    END
    RETURN
*** </region>
    END

