*-----------------------------------------------------------------------------
* <Rating>-26</Rating>
*-----------------------------------------------------------------------------
* Subroutine Type : Subroutine

* Incoming        : ENQ.DATA

* Outgoing        : ENQ.DATA Common Variable

* Attached to     : PORTFOLIO.ALERTS

* Attached as     : Build Routine in the Field BUILD.ROUTINE

* Primary Purpose : To return ONLY the relevant active alert subscription
*                 : for a customer

* Incoming        : Common variable ENQ.DATA Which contains all the
*                 : enquiry selection criteria details

*MODIFICATION HISTORY
*
* 23-Dec-2010 - Initial Version
*
*-----------------------------------------------------------------------------
    SUBROUTINE E.PORTF.ALRT.BUILD(ENQ.DATA)
*-----------------------------------------------------------------------------

*** <region name= Inserts>
*** <desc>Inserts </desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ENQUIRY
    $INSERT I_F.DE.MESSAGE.GROUP

*** </region>
*
    GOSUB INITIALISE
    GOSUB PROCESS
*
    RETURN

*** <region name= INITIALISE>
INITIALISE:
*** <desc>Initialisation of file variables </desc>

    FN.DE.MESSAGE.GROUP = 'F.DE.MESSAGE.GROUP'
    F.DE.MESSAGE.GROUP = ''
    CALL OPF(FN.DE.MESSAGE.GROUP,F.DE.MESSAGE.GROUP)

    FN.EB.ADVICES = 'F.EB.ADVICES'
    F.EB.ADVICES = ''
    CALL OPF(FN.EB.ADVICES,F.EB.ADVICES)

    FN.EB.EVENT.TYPE = 'F.EB.EVENT.TYPE'
    F.EB.EVENT.TYPE = ''
    CALL OPF(FN.EB.EVENT.TYPE,F.EB.EVENT.TYPE)

    FN.TEC.ITEMS = 'F.TEC.ITEMS'
    F.TEC.ITEMS = ''
    CALL OPF(FN.TEC.ITEMS,F.TEC.ITEMS)

    ENQ.NM=ENQ.DATA<1,1>
    CUST.ID=ENQ.DATA<4,1>
    DE.MSG.ID='PWM-Client-Alerts'

    RETURN
*** </region>

*** <region name= PROCESS>
PROCESS:
*** <desc>Categories the alerts into PWM and Account Alerts based on message group
*** and display the appropriate type of alert for the enquiry triggered by the user </desc>

    CALL F.READ(FN.DE.MESSAGE.GROUP,DE.MSG.ID,R.DE.MSG,F.DE.MESSAGE.GROUP,DE.ERR)
    MSG.IDS = R.DE.MSG<DE.MSGRP.MESSAGE.APP>
    CONVERT VM TO FM IN MSG.IDS

    LOOP
        REMOVE MSG.ID FROM MSG.IDS SETTING POS
    WHILE MSG.ID
        DE.MSG.ID = FIELD(MSG.ID,'.',1)

        SEL.CMD = 'SELECT ':FN.EB.ADVICES:' WITH MESSAGE.TYPE EQ ':DE.MSG.ID
        CALL EB.READLIST(SEL.CMD,SEL.EBA,"","","")
        EB.ADV = SEL.EBA<1>

        SEL.EVENT = 'SELECT ':FN.EB.EVENT.TYPE:' WITH EB.ACTIVITY EQ ':EB.ADV
        CALL EB.READLIST(SEL.EVENT,SEL.EVE,"","","")
        EB.EVE = SEL.EVE<1>

        SEL.TEC = 'SELECT ':FN.TEC.ITEMS:' WITH EVENT.TYPE EQ ':EB.EVE
        CALL EB.READLIST(SEL.TEC,TEC.LIST,"","","")

        PWM.EVENTS<-1> = TEC.LIST
    REPEAT
    BEGIN CASE
    CASE (ENQ.NM EQ 'PWM.PF.ALERTS') OR (ENQ.NM EQ 'PWM.PF.ALERTS.REQUEST') OR (ENQ.NM EQ 'PWM.PF.ALERTS.SCV')

        CONVERT FM TO ' ' IN PWM.EVENTS
        ENQ.DATA<2,2> = "EVENT"
        ENQ.DATA<3,2> = "EQ"
        ENQ.DATA<4,2> = PWM.EVENTS
    CASE ENQ.NM EQ 'PWM.AC.ALERTS' OR (ENQ.NM EQ 'PWM.AC.ALERTS.REQUEST') OR (ENQ.NM EQ 'PWM.AC.ALERTS.SCV')
        CONVERT FM TO ' ' IN PWM.EVENTS
        ENQ.DATA<2,2> = "EVENT"
        ENQ.DATA<3,2> = "NE"
        ENQ.DATA<4,2> = PWM.EVENTS
    END CASE

    RETURN

*** </region>

END

