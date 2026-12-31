* Version 37 15/05/01  GLOBUS Release No. G11.1.00 31/10/00
*-----------------------------------------------------------------------------
* <Rating>-8</Rating>
    SUBROUTINE DE.I.CC.SWIFT

* This routine decides which hardware is connected as a SWIFT switch and
* calls the appropriate carrier control module.

************************************************************************

* Modification history

* Written by M.J.Ramsey on 11-04-91 in London
*
* 21/10/96 - GB9601465
*            Treat ALLIANCE as ST200
*
* 20/06/01 - GB0101848
*            To check for existance of a routine the programs
*            check for an entry in VOC. This is not jBASE
*            compatile. Hence changes made to use CHECK.ROUTINE
*            .EXIST to check for routines
*
* 22/02/07 - BG_100013037
*            CODE.REVIEW changes.
*
************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DE.PARM
    $INSERT I_F.DE.PHANTOM.LOG

    F.DE.PARM = ''
    OPEN '','F.DE.PARM' TO F.DE.PARM ELSE
        STOP 'CANNOT OPEN F.DE.PARM'    ;* BG_100013037 - S
    END   ;* BG_100013037 - E
    F.DE.PHANTOM.LOG = ''
    F.JOURNAL = ''
    OPEN '','F.JOURNAL' TO F.JOURNAL ELSE
        STOP 'CANNOT OPEN JOURNAL FILE' ;* BG_100013037 - S
    END   ;* BG_100013037 - E
    OPEN '','F.DE.PHANTOM.LOG' TO F.DE.PHANTOM.LOG ELSE
        STOP 'CANNOT OPEN PHANTOM LOG FILE'       ;* BG_100013037 - S
    END   ;* BG_100013037 - E

    R.PARM = ''
    READ R.PARM FROM F.DE.PARM,'SYSTEM.STATUS' ELSE
        R.PARM = '' ;* BG_100013037 - S
    END   ;* BG_100013037 - E
    IF R.PARM<DE.PAR.SWIFT.HARDWARE> = "ALLIANCE" THEN
        HARDWARE = "ST200"
    END ELSE
        HARDWARE = R.PARM<DE.PAR.SWIFT.HARDWARE>
    END
    MODULE = "DE.I.":HARDWARE:".":R.PARM<DE.PAR.SWIFT.PROTOCOL>:'.':R.PARM<DE.PAR.MACHINE.ID>
    ROUTINE.NAME = MODULE     ;**GB0101848 S
    COMPILED.OR.NOT = '' ; RETURN.INFO = ''
    CALL CHECK.ROUTINE.EXIST(ROUTINE.NAME,COMPILED.OR.NOT,RETURN.INFO)
    IF NOT(COMPILED.OR.NOT) THEN        ;**GB0101848 E
        R.PHANT = ''
        READ R.PHANT FROM F.DE.PHANTOM.LOG,"DE.I.CC.SWIFT" ELSE
            R.PHANT = ''
        END
        R.PHANT<DE.PHL.LAST.TERMINATION> = 'NO INTERFACE'
        R.PHANT<DE.PHL.LAST.ACTIVITY> = OCONV(DATE(),'D2 E'):" ":OCONV(TIME(),'MTS')
        R.PHANT<DE.PHL.PHANTOM.NO> = @USERNO
        WRITE R.PHANT TO F.DE.PHANTOM.LOG,"DE.I.CC.SWIFT"
        PRINT 'NO INTERFACE INSTALLED/AVAILABLE'
        SLEEP 2
        RETURN
    END

    CALL @MODULE

    RETURN
END
