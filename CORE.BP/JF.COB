*-----------------------------------------------------------------------------
* <Rating>-36</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE JF.COB
*
** Generic routine to connect to Framework and execute Framework Job.
** Routine depends on CALLJEE functionality to connect to JEE Inbound JCA.
** To configure the Job, create PGM.FILE record with the ID which has to be the 
** same as the name of the Chrysalis Job and Batch job field has to be @JF.COB.
** Connection ADDRESS and PORT have to be configured as attribute in the TSA.SERVICE 
** record of the service which is running the job. The attribute name is JF.CONNECTION
** and the value is in the format <IP_ADDRESS>:<PORT_NUMBER>, e.g. 10.44.5.55:55006 .
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_BATCH.FILES
    $INSERT I_TSA.COMMON
    $INSERT I_GTS.COMMON    
    
    GOSUB INITIALIZE

    GOSUB CALL.JOB

    RETURN
    
*******************************************************
INITIALIZE:

    JOB.DEF.NAME = BATCH.INFO<3>
    ACTIVATION="COB"
    * type of the message, "job" for Job processing
    JMS.MSG="job"  
    * job name, which identifies Job registered and configured in Chrysalis framework
    JMS.MSG<2>=JOB.DEF.NAME
    JMS.MSG<3>=ID.COMPANY
    JMS.MSG<4>=AGENT.NUMBER

RETURN
*******************************************************
CALL.JOB:

    INCLUDE JBC.h

    CONNECTION.DETAILS = ''
    CALL JF.GET.CONNECTION.DETAILS(CONNECTION.DETAILS)
    IF CONNECTION.DETAILS <> '' THEN
        ADDRESS = CONNECTION.DETAILS<1>
        PORT = CONNECTION.DETAILS<2>
        IF PORT = '' THEN 
            PORT = 55006  ;* default port number
        END
    END ELSE
        ERROR.CODE = "JF-COB.CANNOT.CONNECT"
        ERROR.DETAIL = "Framework IP address and port number are not specified for current TSA.SERVICE."
        GOSUB ERROR
        RETURN ;* exception
    END
   
    * bug in CALLJEE => End COB transaction (started in BATCH.JOB.CONTROL) and open JEE connection before starting a new transaction    
    CALL EB.TRANS('END',RMSG)
    
    *  bug in CALLJEE? => getting ADDRESS and PORT from JF.GET.CONNECTION.DETAILS does not work at the moment, ADDRESS and PORT have to be hardcoded
    CALL EB.TRANS('START',RMSG)
    
    JEECON = JEEOpen(ADDRESS, PORT)
    ERR.NO = JEEActivate(JEECON,ACTIVATION,JMS.MSG)
    * bug in CALLJEE => Do not close JEE connection before a TRANSABORT (issued in FATAL.ERROR)
    *JEEClose(JEECON)

    IF ERR.NO <> 0 THEN
        ERROR.CODE = "JF-COB.CANNOT.CONNECT"
        ERROR.DETAIL = "Cannot connect to JEE listener on the address: ":ADDRESS:" port: ":PORT
        GOSUB ERROR
        RETURN ;* exception
    END

    RESPONSE = JMS.MSG
   
    IF RESPONSE<1> <> "true" THEN
        ERROR.CODE = "JF-COB.ERROR"
        ERROR.DETAIL = RESPONSE<2>
        GOSUB ERROR;
        RETURN ;* exception
    END
    
RETURN   
*******************************************************
ERROR:

    SOURCE.INFO = ""
    SOURCE.INFO<1> = "JF.COB"
    SOURCE.INFO<2> = "BUSINESS OBJECT TYPE"          
    SOURCE.INFO<3> = "RECORD.KEY"
    SOURCE.INFO<4> = ERROR.DETAIL
    SOURCE.INFO<5> = "FALSE"
    SOURCE.INFO<6> = ERROR.CODE
    SOURCE.INFO<7> = ""
    CALL FATAL.ERROR(SOURCE.INFO)

RETURN
*******************************************************
    
END

