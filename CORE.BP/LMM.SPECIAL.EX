* Version 12 02/06/00  GLOBUS Release No. 200509 29/07/05
*-----------------------------------------------------------------------------
* <Rating>3311</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE LMM.SPECIAL.EX
* Version 10 04/08/97  GLOBUS Release No. G8.1.00 30/10/97
REM "LMM.SPECIAL.EX",840424-001 * select program in action line
*
* Special version of EX - returns to calling program when F1 is taken
* to exit current application
*
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_SUBNAMES
$INSERT I_SCREEN.VARIABLES
$INSERT I_F.DATES
$INSERT I_PGM.TABLE
$INSERT I_F.USER
*
*************************************************************************
*
* NOTE: The following lines are asterixed out - different from EX
*
* 29/07/97 - GB9700875
*            Activity now keyed on user, code moved to EB.UPDATE.ACTIVITY
*
***      PHNO = "";******************
*
***      RELEASE; CALL OVERLAY.EX  ; PRINT S.SCREEN.ON:;******************
*
* The following line has been added to clear "E" so that it can be used
* to pass error messages back to the calling program
*
      E = ''
*
* 06/03/00 - GB0000227
*            To solve the difference of viewing a record directly in
*            DE.O.HEADER and via DE.MM.DISPLAY.
*
* 24/09/02 - GLOBUS_EN_10001221
*          Conversion Of all Error Messages to Error Codes
*
* 18/03/04 - EN_10002211
*            Code review changes - Financials
*            Release ACTIVITY file along with id ID.COMPANY
*
*************************************************************************
*
APPLICATION.INPUT:
*
      IF INPUT.BUFFER = "" THEN IF LEVEL.NO > 0 THEN
*
* display header with text 'SELECT APPLICATION' (except input.buffer has
* a value for next display or autom. SIGN.ON follows)
*
* screen handler insert
         S.EOF = 24 + LEN(T.REMTEXT(7))
         PRINT @(24-S.CURSOR.BACK,L1ST-4): S.CLEAR.EOL: @(S.EOF,L1ST-4): S.REVERSE.VIDEO.OFF:
         PRINT @(24-S.CURSOR.BACK,L1ST-4): S.REVERSE.VIDEO.ON: T.REMTEXT(7): S.REVERSE.VIDEO.OFF: @(8,22):
* T.REMTEXT(7) = 'SELECT APPLICATION'
      END
*
      PGM.VERSION = "" ; MAT R.VERSION = "" ; V$FUNCTION = "" ; ID.NEW = ""
      ID.NEW.LAST = "" ; APPLICATION = ""
*
      BEGIN CASE
         CASE LEVEL.NO = 0 ; INPUT.BUFFER = "SIGN.ON"
* Starting from zero forces SIGN.ON
         CASE LEVEL.NO = 1 ; T.CONTROLWORD = ""
         CASE OTHERWISE ; T.CONTROLWORD = C.U
      END CASE
*
*------------------------------------------------------------------------
*
      CALL INP(T.REMTEXT(1),8,22,70.2,"A")
* T.REMTEXT(1) = 'AWAITING APPLICATION'
      IF COMI[1,1] = "@" THEN COMI = COMI[2,99]
* Cancel '@' (from INPUT.BUFFER or - mistake - from input)
*
*------------------------------------------------------------------------
*
* Ask for Controlword using - may be '?'-Level or Ctrl-U = Returning
* from '!'-Level (LEVEL.UP)
*
      IF COMI[1,1] = "?" THEN
         CALL HELP.LIST("MAINMENU")
         IF ETEXT THEN E = ETEXT ; GOTO PGM.ERROR
         GOTO SELECT.DISPLAY
      END
*
*------------------------------------------------------------------------
*
      IF CONTROLWORD.OK = "Y" THEN
         CALL LEVEL.UP.EX ; GOTO APPLICATION.INPUT
      END
*
*------------------------------------------------------------------------
*
* Ask for valid application (and - first - ask for Background run and
* install INPUT.BUFFER)
*
      IF FIELD(COMI," ",1) = "B" THEN
         ID.ALL = "B" ; COMI = FIELD(COMI," ",2,999)
      END ELSE
         ID.ALL = ""
      END
      IF INDEX(COMI," ",1) > 0 THEN
         INPUT.BUFFER = TRIM(INPUT.BUFFER:" ":FIELD(COMI," ",2,99))
         COMI = FIELD(COMI," ",1)
      END
      CALL IN2PV("30.2","PV":FM:"HULTMW") ; PGM.TYPE = PGM.TYPE.NEXT
      IF ETEXT <> "" THEN
         E = ETEXT
*
PGM.ERROR:
*
         PRINT @(13,21):TIMEDATE()[1,8]:
*
* NOTE: The following line is different from EX - if an error has
* occurred, the error message is passed back to the application in "E"
* and it is up to the calling program to display it
*
         RETURN                          ; ***************************
      END
      IF ID.ALL THEN
         IF PGM.TYPE[1,1] <> "M" OR NOT(INDEX(PGM.TYPE,".PHN",1)) THEN
            E ="DE.RTN.INVALID.BACKGROUND.USE.1" ; GOTO PGM.ERROR
         END
      END
      IF INDEX(COMI,",",1) > 0 THEN
         PGM.VERSION = ",":FIELD(COMI,",",2) ; COMI = FIELD(COMI,",",1)
      END
*
*------------------------------------------------------------------------
*
* Read DATES record to control valid run of application
*
      IF LEVEL.NO > 0 THEN
         IF INDEX(PGM.TYPE,".NOD",1) = 0 THEN
* No Read when type flagged with '.NOD' (No Date) (= e.g. pgm. DATES and
* SIGN.ON)
            F.DATES = "" ; CALL OPF("F.DATES",F.DATES)
            MATREAD R.DATES FROM F.DATES, ID.COMPANY
               ELSE E = "DE.RTN.DATES.REC.MISS.1" ; MAT R.DATES = '' ; GOTO PGM.ERROR
         END
* company must start with DATES-input (and DATES-input controls end of
* last operating etc.)
         R.DATES(0) = "" ; R.DATES(12) = "" ; R.DATES(13) = ""
* cancel not used internal fields of date record
         IF TODAY <> R.DATES(EB.DAT.TODAY) THEN
            TODAY = R.DATES(EB.DAT.TODAY)
            IF LEVEL.NO > 0 THEN
               CALL STANDARD.DISPLAY
               PRINT S.SCREEN.ON:
* repeat STANDARD.DISPLAY when DATE has changed
            END
         END
* Define often used DATES variables
      END
*
*------------------------------------------------------------------------
*
* Ask for valid input according to LEVEL.NO and DATE.STATUS
*
      IF LEVEL.NO > 1 THEN IF INDEX(PGM.TYPE,".NO!",1) > 0 THEN
         E ="DE.RTN.INVALID.APP..1" ; GOTO PGM.ERROR
      END
*
*
*------------------------------------------------------------------------
*
* Check valid application by User's profile (and install table T.PWP
* for faster control of later inputs - VERSION, FUNCTION etc.)
*
      T.PWP = "" ; Y = 1 ; X = 1
      LOOP WHILE X DO
         LOCATE COMI IN R.USER<EB.USE.APPLICATION,Y> SETTING X
            ELSE X = 0
         IF X THEN
            GOSUB COMPANY.CHECK
            IF X THEN
               IF NOT(R.USER<EB.USE.VERSION,X>) THEN
                  IF R.USER<EB.USE.FUNCTION,X> = "N" THEN
                     GOTO NO.PASSWORD.FOR.APPLICATION
                  END
               END
               Y = X+1 ; T.PWP<-1> = X
            END ELSE
               Y += 1 ; X = 1
            END
         END
* update pointers to definitions in version record
      REPEAT
      IF T.PWP = "" THEN
* when no password for selected pgm
* 1. pgm. may be executed without password (T.PWP = -1)
* 2. there may be a global password
         IF INDEX(PGM.TYPE,".NOU",1) > 0 THEN
            T.PWP = -1
         END ELSE
            X = 1 ; Y = 1                ; * GB0000227
            LOOP WHILE X
               LOCATE "ALL.PG" IN R.USER<EB.USE.APPLICATION,Y> SETTING X
                  ELSE X = ""
               IF X THEN                 ; * GB0000227
                  GOSUB COMPANY.CHECK
* GB0000227 S
                  IF X THEN
                     Y = X + 1 ; T.PWP<-1> = X
                  END ELSE
                     Y += 1 ; X = 1
                  END
               END
            REPEAT
            IF T.PWP = ' ' THEN
* GB0000227 E
* ask for a password for the type of the program
*               IF X = "" THEN  ; * GB0000227
               Y = "ALL.PG.":PGM.TYPE[1,1]
               X = 1 ; YX = 1            ; * GB0000227
               LOOP WHILE X              ; * GB0000227
                  LOCATE Y IN R.USER<EB.USE.APPLICATION,YX> SETTING X
                     ELSE X = ""
                  IF X THEN              ; * GB0000227
                     GOSUB COMPANY.CHECK
* GB0000227 S
                     IF X THEN
                        YX = X + 1 ; T.PWP<-1> = X
                     END ELSE
                        YX += 1 ; X = 1
                     END
                  END
               REPEAT
            END
         END
      END
* GB0000227 E
      IF T.PWP = "" THEN
*
NO.PASSWORD.FOR.APPLICATION:
*
         CALL PRO("NO PASSWORD FOR APPLICATION=":COMI)
         E ="DE.RTN.SECURITY.VIOLATION.1" ; GOTO PGM.ERROR
      END
*
*------------------------------------------------------------------------
*
* Check Version
*
      APPLICATION = COMI
      IF YPGM.TITLE = "" THEN SCREEN.TITLE = APPLICATION
         ELSE SCREEN.TITLE = YPGM.TITLE
      IF PGM.VERSION <> "" THEN
         CALL VERSION.EX
         IF ETEXT <> "" THEN E = ETEXT ; GOTO PGM.ERROR
      END
*
*------------------------------------------------------------------------
*
      IF R.USER<EB.USE.APPLICATION.LOG> = "Y" THEN
         IF APPLICATION <> "SIGN.ON" THEN CALL PRO("")
      END
* write protocol line
*
*------------------------------------------------------------------------
*
* Notice run of APPLICATION in ACTIVITY file
*
      CALL EB.UPDATE.ACTIVITY("UPDATE")  ; * GB9700875
*
      IF LEVEL.STATUS = "" THEN
         YTEXT = SCREEN.TITLE:PGM.VERSION
* screen handler insert
         S.EOF = 24 + LEN(YTEXT)
         PRINT @(24-S.CURSOR.BACK,L1ST-4): S.CLEAR.EOL: @(S.EOF,L1ST-4): S.REVERSE.VIDEO.OFF
         PRINT @(24-S.CURSOR.BACK,L1ST-4): S.REVERSE.VIDEO.ON: YTEXT: S.REVERSE.VIDEO.OFF: @(8,22):
      END
*
*------------------------------------------------------------------------
*
      OVERRIDE.FLAG=0
      ROUTINE = APPLICATION ; CALL @ROUTINE
*
* Clear (possibly used) common variables and Select list
*
      VAL.TEXT = "" ; MAT R.NEW = "" ; MAT R.OLD = "" ; MAT R.NEW.LAST = ""
      LOCAL1 = "" ; LOCAL2 = "" ; LOCAL3 = "" ; LOCAL4 = ""
      LOCAL5 = "" ; LOCAL6 = "" ; LOCAL7 = "" ; LOCAL8 = ""
      T.AUTH.PAGE = "" ; T.ENRI = "" ; T.ETEXT = "" ; T.FIELDNO = ""
      T.FUNCTION = "" ; T.LOCREF = "" ; T.MULTI.PAGE = ""
      T.OV.CLASS = "" ; T.PWD = "" ; T.PWP = "" ; ID.R = "" ; MAT R = ""
      T.SEQU = "" ; T.SUB.ASSOC = "" ; T.VAL.ASSOC = "" ; SCREEN.TITLE = ""
      PGM.VERSION = "" ; V$FUNCTION = "" ; OVERRIDE.FLAG=0 ; T.SELECT = ""
      CLEARSELECT
*
* Notice end of APPLICATION (cancel) in AVITIVITY file
*
      IF LEVEL.NO = 1 THEN
*
         IF PRINTER.STATUS = 'OPEN' THEN           ; * P-function output still open
            CALL PRINTER.CLOSE('P.FUNCTION',0,'')
            PRINTER.STATUS = ''          ; * Clear it for next time
         END
* close printer (if on)
*
         IF @LOGNAME = 'd05008' THEN     ; * GB9700875
            CALL EB.UPDATE.ACTIVITY("DELETE")
         END ELSE                        ; * GB9700875
LOCK.ACTIVITY.RECORD.FOR.DELETE:
*
            READU YR.ACTIVITY FROM F.ACTIVITY, ID.COMPANY LOCKED
               TEXT = "FILE=F.ACTIVITY ID=":ID.COMPANY ; CALL LCK
               GOTO LOCK.ACTIVITY.RECORD.FOR.DELETE
            END ELSE
               YR.ACTIVITY = ""
            END
            IF YR.ACTIVITY <> "" THEN
               LOCATE TNO IN YR.ACTIVITY<1,1> BY "AR" SETTING Y
                  ELSE Y = ""
               IF Y <> "" THEN
                  FOR X = 1 TO 5
                     YR.ACTIVITY = DELETE(YR.ACTIVITY,X,Y,0)
                  NEXT X
                  IF YR.ACTIVITY<1> = "" THEN
                     DELETE F.ACTIVITY, ID.COMPANY
                  END ELSE
                     WRITE YR.ACTIVITY TO F.ACTIVITY, ID.COMPANY
                  END
* cancel activity file record resp. whole record
               END
            END
            RELEASE F.ACTIVITY, ID.COMPANY ; YR.ACTIVITY = ""          ; * EN_10002211 S/E
         END                             ; * GB9700875
      END
*
*------------------------------------------------------------------------
*
SELECT.DISPLAY:
*
* Show menu when definied in INIT.APPLICATION line of user
*
      IF INPUT.BUFFER = "" THEN IF LEVEL.NO = 1 THEN
         IF INDEX(R.USER<EB.USE.INIT.APPLICATION>,"?",1) THEN
            INPUT.BUFFER = R.USER<EB.USE.INIT.APPLICATION>
         END
      END
*
* NOTE: The following line has been added to return to calling program
* after exit from an application
*
      RETURN                             ; **********************
      CALL STANDARD.DISPLAY ; PRINT S.SCREEN.ON: ; GOTO APPLICATION.INPUT
*
*************************************************************************
*
COMPANY.CHECK:
*
      IF X <> "" THEN IF R.USER<EB.USE.COMPANY.RESTR,X> <> "" THEN
         IF R.USER<EB.USE.COMPANY.RESTR,X> <> ID.COMPANY THEN X = ""
      END
* look for agreement with COMPANY.CODE
      RETURN
*
*************************************************************************
   END
