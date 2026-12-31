*-----------------------------------------------------------------------------
* <Rating>-43</Rating>
*-----------------------------------------------------------------------------
* Subroutine Type : Subroutine

* Incoming        : ENQ.DATA

* Outgoing        : ENQ.DATA Common Variable

* Attached as     : Build Routine in the Field BUILD.ROUTINE

* Primary Purpose : To return information pertaining only to Private Clients
*

* Incoming        : Common variable ENQ.DATA Which contains all the
*                 : enquiry selection criteria details

*MODIFICATION HISTORY
*
* 23-Feb-2011 - Initial Version
*
*-----------------------------------------------------------------------------
    SUBROUTINE E.PVT.CO.BUILD(ENQ.DATA)
*-----------------------------------------------------------------------------

*** <region name= Inserts>
*** <desc>Inserts </desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.ENQUIRY


*** </region>
*
    GOSUB INITIALISE
    GOSUB PROCESS
*
    RETURN

*** <region name= INITIALISE>
INITIALISE:
*** <desc>Initialisation of file variables </desc>
    FN.SAM = 'F.SEC.ACC.MASTER'
    F.SAM = ''
    CALL OPF(FN.SAM,F.SAM)
    FILE.NM=R.ENQ<ENQ.FILE.NAME>

    SEL.CMD ='SELECT ':FN.SAM:' CUSTOMER'
    CALL EB.READLIST(SEL.CMD,SEL.CUST,"","","")
    NEW.LIST=SEL.CUST
    CHANGE FM TO '... ' IN NEW.LIST
    NEW.LIST=NEW.LIST:'...'
    CONVERT FM TO ' ' IN SEL.CUST

    RETURN
*** </region>

*** <region name= PROCESS>
PROCESS:

    BEGIN CASE
    CASE FILE.NM='ACCOUNT.OVERDRAWN'
        ENQ.DATA<2,1> = "CUSTOMER"
        ENQ.DATA<3,1> = "EQ"
        ENQ.DATA<4,1> = SEL.CUST
    CASE FILE.NM='LIMIT'
        ENQ.DATA<2,1> = "@ID"
        ENQ.DATA<3,1> = "LK"
        ENQ.DATA<4,1> = NEW.LIST
    CASE FILE.NM='COLLATERAL'
        ENQ.DATA<2,1> = "@ID"
        ENQ.DATA<3,1> = "LK"
        ENQ.DATA<4,1> = NEW.LIST
    END CASE

    RETURN

*** </region>

END

