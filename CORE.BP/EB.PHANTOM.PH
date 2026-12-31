*-----------------------------------------------------------------------------
* <Rating>-14</Rating>
*-----------------------------------------------------------------------------
* Version 6 19/10/00  GLOBUS Release No. 200508 30/06/05
*
    PROGRAM EB.PHANTOM.PH
*
*************************************************************************
*
*  Description :
*
*  Executed as a phantom from EB.PHANTOM.RUN to call 'site-specific'
*  routines (RUN.ROUTINE).
*
*************************************************************************
*
*  Modifications :
*
*  xx/xx/94   -   GB9400932
*                 Initial Version.
* 24/03/99 - GB9900510
*            Set up common varible with phantom id
*
* 21/09/00 - GB002310
*            Change EB.PHANTOM.PH to be a PROGRAM to make it work in jBASE.
*
* 19/10/00 - GB0002688
*            Change the RETURN to STOP since it is a PROGRAM
*            and not a subroutine
*
* 20/02/03 - GLOBUS_BG_100003483
*            Converted '$' to '_' in routine name.
*
* 04/06/03 - GLOBUS_BG_100004358
*            Conversion "$" & "_"  to "."  in routine name.
*            (overwrite/ignore the previous conversion of  "$" to "_").
*            This is to ensure that routines will compile and work in
*            jBASE 4.1 and on non ASCII platforms.
*
* 31/08/05 - CI_10034102
*            Even with the above two fixes, its still able to verify an
*            Active Phantom. Addtional fix done to stop the same.
*            Ref: HD0511142
*
* 08/05/06 - CI_10040980
*            Need to save and restore the common variable APPLICATION.
*            Since APPLICATION loses its original value, it causes the Phantom
*            to not stop @ the first stop request.
*            Ref:HD0604683
*
* 17/06/11 - Task 229191/ Defect 225578
*            Update the process id running on respective port in the PHANT.PROCESS.ID AND concat to PORT.NO
*
*************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.EB.PHANTOM
    $INSERT JBC.h
*
    CALL OPF('F.EB.PHANTOM',F.EB.PHANTOM)
*
    ID.NEW = FIELD(@SENTENCE,' ',2)
*
    SAVE.PHNO = PHNO
    EB.CTRL.ID = ID.NEW
    C$EB.PHANTOM.ID = ID.NEW
    SAVE.APPLICATION = APPLICATION
    MATREAD R.NEW FROM F.EB.PHANTOM, ID.NEW THEN

        R.NEW(GTS.STATUS) = "ACTIVE"
        R.NEW(GTS.RUN.STATUS) = "RUNNING"
        R.NEW(GTS.PHANTOM.PID) = ""
        PHANT.PROCESS.ID = "" 
        

        PORT.NO = @USERNO     ;* get the port id here
        PHANT.PROCESS.ID = JBASEGetPidFromPort(PORT.NO) ;* Get the process id & process id running on specified port
        R.NEW(GTS.PHANTOM.PID)= PORT.NO:'-':PHANT.PROCESS.ID      
        MATWRITE R.NEW TO F.EB.PHANTOM, ID.NEW    ;* update eb.phantom with the port.id
*
        RUN.ROUTINE = R.NEW(TD.RUN.ROUTINE)
        CALL @RUN.ROUTINE


*  Update EB.PHANTOM Status.
*
        CALL OPF('F.EB.PHANTOM',F.EB.PHANTOM)
        READ R.EB.PHANTOM FROM F.EB.PHANTOM, EB.CTRL.ID THEN
            R.EB.PHANTOM<GTS.STATUS> = "CLOSED"
            R.EB.PHANTOM<GTS.PHANT.STOP.REQ> = ""
            R.EB.PHANTOM<GTS.PHANTOM.PID> = ""
            R.EB.PHANTOM<GTS.RUN.STATUS> = ETEXT
*
            WRITE R.EB.PHANTOM ON F.EB.PHANTOM, EB.CTRL.ID
        END
    END
    PHNO = SAVE.PHNO
    APPLICATION = SAVE.APPLICATION
    STOP  ;* GB0002310
*
THE.END:
    RETURN TO THE.END
    STOP  ;* GB0002688
*
END

