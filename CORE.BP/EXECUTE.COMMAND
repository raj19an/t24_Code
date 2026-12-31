*-----------------------------------------------------------------------------
* <Rating>345</Rating>
*-----------------------------------------------------------------------------
* Version 3 02/06/00  GLOBUS Release No. 200508 30/06/05
* 16/10/95 GLOBUS Release No. G7.0.00
      SUBROUTINE EXECUTE.COMMAND(START.FILE, START.ID, START.RECORD,COMMAND)

*
* GB9501203 - This Subroutine executes the command that has been entered into the
*             PRINTER.ID COMMAND field.
*             Any command entered into this field is an alternative to spooling a report
*             to a printer.
*
* 06/05/04 - BG_100006610
*            Core Routines Performance changes
*
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_SCREEN.VARIABLES


***************************************************************
*  Initialise Variables.

      FIELD.SPEC = "1X0X>1X0X"
      ACTION.LINE.POS = @(10,22)         ; *  Cursor position for action line msgs.
      ETEXT = ''


***************************************************************

      CMND.TO.EXEC = COMMAND             ; * Command to be parsed
      IF CMND.TO.EXEC THEN
         CONVERT @SM TO '' IN CMND.TO.EXEC         ; * Only used when command > 50 chars.
         CONVERT @VM TO @FM IN CMND.TO.EXEC
         EXEC.COMMANDS = DCOUNT(CMND.TO.EXEC,FM)
         FOR X = 1 TO EXEC.COMMANDS
            FIELD.NAME.CHK = CMND.TO.EXEC<X>
            POS1 = 0
            IDX.POS = 1
            LOOP
               POS = INDEX(FIELD.NAME.CHK,"&",IDX.POS)
            UNTIL NOT(POS)
               IF NOT (POS1) THEN
                  POS1 = POS
                  IDX.POS += 1
               END ELSE
                  FIELD.NAME = FIELD.NAME.CHK[POS1+1,POS-(POS1+1)]
                  IF MATCHFIELD(FIELD.NAME,FIELD.SPEC,1) THEN          ; * Field Spec
                     CALL FIELD.JOIN(START.FILE,START.ID,START.RECORD,FIELD.NAME,R.DATA)   ; * Get data
                     IF ETEXT = '' THEN FIELD.NAME.CHK = FIELD.NAME.CHK[1,POS1-1]:R.DATA:FIELD.NAME.CHK[POS+1,9999]
                     IDX.POS -= 1
                  END ELSE
                     IDX.POS += 1
                  END
                  POS1 = 0
               END
            REPEAT
            CMND.TO.EXEC<X> = FIELD.NAME.CHK
            EXECUTE CMND.TO.EXEC<X>
         NEXT X
      END

      RETURN
   END
