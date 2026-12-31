*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.MB.EXT.PROCESS.TRIGGER(ENQ.DATA)

*
* Subroutine Type : Subroutine
* Attached to     : Attached to enquiry EXT.PROCESS.TRIGGERED
* Attached as     : Build Routine
* Primary Purpose : To Trigger External Process
*
* Incoming        :  ENQ.DATA
* ------------------------------------------------------------------------
* Outgoing        : ENQ.DATA
* ------------------------------------------------------------------------


    $INSERT I_EQUATE
    $INSERT I_COMMON
    $INSERT I_ENQUIRY.COMMON


    PROCESS.ID = ENQ.DATA<4,1>
    PROCESS.VERSION = ENQ.DATA<4,2>

    PROCESS.ID = CHANGE(PROCESS.ID,'.','_')

*External Process id fomred with Process Id / Process Version

    EXT.PROCESS = PROCESS.ID:'/':PROCESS.VERSION

    CALL EB.SUBMIT.NOTIFICATION('EXTERNAL.ACTIVITY.STATUS','T24INITBPEL',EXT.PROCESS,TOKEN.ID,ERROR.VAR)

    RETURN
