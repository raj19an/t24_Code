* Version 31 25/05/01  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>6052</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DE.MM.PRINT.SWIFT(DISPLAY.CODE,MESSAGE.KEY,MSG.NO,ARCHIVE,ERR.MSG)
*
* DE.MM.PRINT.SWIFT - Print selected messages which have been formatted
* for SWIFT.  If msg.no is passed, print only that frame number,
* otherwise print all frames for this message.  Called from
* DE.MM.PRINT.MSG, DE.O.DISPOSITION.CONTROL, DE.DISP, DE.MM.DISPLAY and
* DE.MM.HISTORY.DISPLAY
*
* 21/04/92 - GB9200262
*            Merge of HYPO changes. HY9200702 Don't use CRLF as the
*            delimiter for incoming messages as this screws up remote
*            journalling
*
* 11/07/97 - GB9700823
*            If the message is an incoming SWIFT message, start
*            enrichment on the first line (as the SWIFT header may have
*            been removed by DE.CC.GENERIC).
*
* 02/03/98 - GB9800181
*            Ensure that the correct formatted file is accessed when
*            displaying messages
*17/05/2001 - GB0100970
*               currently in swift length of tag - 23 char & value 56 char
*               with spaces totatl to 79 , If  the the value of the tag
*               exceeds 56 char, globus does not display it in full.
*               To overcome this, the total length of display is
*               increased to 104 ( tag - 24 , value - 80 )
*
* 01/10/03 - CI_10013147
*            Tag numbers are not identified correctly, while trying to
*            update Tag description.  Changes are now made to extract
*            the Tag numbers correctly that will be embedded between
*            two colon symbols, provided the first char is a colon.
*            (Note:  Tag contents will not have a colon or hyphen as
*            the first char of a line)
*
**************************************************************************
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.DE.HEADER
$INSERT I_SCREEN.VARIABLES
$INSERT I_F.DE.PARM
*
      DIM R.HEAD(DE.HDR.DIM)
      DIM R.PARM(DE.PAR.DIM)
*
      REPORT.ID = 'DE.FORMATTED.SWIFT'
*
      EQU CR TO CHARX(013)
      EQU LF TO CHARX(010)
      EQU F1 TO C.U
      EQU F2 TO C.B
      EQU F3 TO C.F
      EQU F7 TO CHARX(029)
      EQU F8 TO CHARX(030)
*
      IF ERR.MSG THEN
         DISPLAY.MSG = 0
         ERR.MSG = ''
      END ELSE DISPLAY.MSG = 1
*
      V$SPACE = " "
      FIELD.STARTING.POS = 0
      MESSAGE.BATCHING = 0
      IF ARCHIVE = "B" THEN BATCH = 1 ELSE BATCH = 0
      RETURN.CODE = ""
      ERROR.TEXT = S.BELL:@(19,23):S.CLEAR.EOL:@(19,23)
      CONTINUE.TEXT = @(19,23):S.CLEAR.EOL:@(19,23)
      REMOVE.ERROR.TEXT = @(19,23):S.CLEAR.EOL
      PRINT.SCREEN.LINE = 4
*
      IF DISPLAY.MSG THEN
         PRINT @(24 - S.CURSOR.BACK,0):S.CLEAR.EOL:@(46 - S.CURSOR.BACK,0):S.REVERSE.VIDEO.OFF:
         PRINT @(24 - S.CURSOR.BACK,0):S.REVERSE.VIDEO.ON:'DISPLAY SWIFT MESSAGES':S.REVERSE.VIDEO.OFF:
         PRINT @(0,2):S.CLEAR.EOL:
      END
*
      IF DISPLAY.CODE = '' THEN
         FOR I = 4 TO 19
            PRINT @(1,I):S.CLEAR.EOL
         NEXT I
         PRINT @(1,4):'Do you want to display or print the message':
         PRINT @(1,5):'Enter D (Display), P (Print) or <RETURN> to end':
5:
         PRINT @(1,6):
         INPUT DISPLAY.CODE,2:
         IF DISPLAY.CODE = '' THEN RETURN
         IF DISPLAY.CODE <> 'D' THEN
            IF DISPLAY.CODE <> 'P' THEN
               PRINT ERROR.TEXT:FMT('Enter D, P or <RETURN>','60R'):
               GOTO 5
            END
         END
      END
      IF DISPLAY.MSG THEN
         FOR I = 4 TO 19
            PRINT @(1,I):S.CLEAR.EOL
         NEXT I
         PRINT REMOVE.ERROR.TEXT:
      END
*
* Open files
*
      F.DE.TRANSLATION = ""
      CALL OPF("F.DE.TRANSLATION",F.DE.TRANSLATION)
      F.DE.HEADER = ""
      F.DE.HISTORY = ''
      F.DE.PARM = ''
*
      BEGIN CASE
         CASE BATCH
            DE.HEADER = 'F.DE.O.HEADER'
            DE.HISTORY = 'F.DE.O.HISTORY'
*
         CASE MESSAGE.KEY[1,1] = 'D'
            IF ARCHIVE THEN
               DE.HEADER = 'F.DE.O.HEADER.ARCH'
            END ELSE DE.HEADER = 'F.DE.O.HEADER'
            DE.HISTORY = 'F.DE.O.HISTORY'
*
         CASE OTHERWISE
            IF ARCHIVE THEN
               DE.HEADER = 'F.DE.I.HEADER.ARCH'
            END ELSE DE.HEADER = 'F.DE.I.HEADER'
            DE.HISTORY = 'F.DE.I.HISTORY'
      END CASE
*
      CALL OPF(DE.HEADER,F.DE.HEADER)
      CALL OPF(DE.HISTORY,F.DE.HISTORY)
      CALL OPF('F.DE.PARM',F.DE.PARM)
*
*
      FOUND = 1
      MATREAD R.PARM FROM F.DE.PARM,"SYSTEM.STATUS" ELSE FOUND = 0 ; MAT R.PARM = ''
      IF NOT(FOUND) THEN
         ERR.MSG = "System.status record on parameter file not found"
         RETURN
      END
*
* Determine the network in use. This may be SWIFT I or SWIFT II.
*
      IF R.PARM(DE.PAR.SWIFT.NETWORK)[1,1] = 1 THEN NETWORK = 1 ELSE NETWORK = 2
      MATREAD R.HEAD FROM F.DE.HEADER,MESSAGE.KEY ELSE MAT R.HEAD = ''
      IF R.HEAD(DE.HDR.MSG.DISP)<1,MSG.NO> = 'BATCHING' THEN MESSAGE.BATCHING = 1 ELSE MESSAGE.BATCHING = 0
      CARRIER = FIELD(R.HEAD(DE.HDR.CARRIER.ADDRESS.NO)<1,MSG.NO>,'.',1)
*
      FORMATTED.FILE = ''
      CALL OPF('F.DE.O.MSG.':CARRIER,FORMATTED.FILE)
*
* Message key has been entered.  It must reference at least one
* record on the output files
*
      IF MSG.NO = '' THEN MSG.NO = 1
      TEMP.MESSAGE.KEY = MESSAGE.KEY
      IF MESSAGE.KEY[1,1] = 'D' THEN TEMP.MESSAGE.KEY = TEMP.MESSAGE.KEY:'.':MSG.NO
      READ OUTPUT FROM FORMATTED.FILE,TEMP.MESSAGE.KEY ELSE
         READ OUTPUT FROM F.DE.HISTORY,TEMP.MESSAGE.KEY ELSE
            ERR.MSG = 'Record does not exist'
            RETURN
         END
      END
      IF MESSAGE.KEY[1,1] = "R" THEN CONVERT VM:SM TO CR:LF IN OUTPUT
      IF DISPLAY.CODE = 'P' THEN
         IF BATCH THEN PRINT @(1,PRINT.SCREEN.LINE):"PRINTING ":MESSAGE.KEY: ELSE
            IF DISPLAY.MSG THEN PRINT @(1,PRINT.SCREEN.LINE):'PRINTING ':TEMP.MESSAGE.KEY[1,9]:'-':TEMP.MESSAGE.KEY[10,9]:
         END
         PRINT.SCREEN.LINE = PRINT.SCREEN.LINE + 1
      END
*
* Get translation from header file
*
      IF R.HEAD(DE.HDR.TRANSLATION) THEN
         LOCATE R.HEAD(DE.HDR.TRANSLATION)<1,MSG.NO> IN T.LANGUAGE<1> SETTING TRANSLATION ELSE TRANSLATION = 1
      END ELSE TRANSLATION = 1
*
* Format record for printing
*
      IF DISPLAY.CODE = "P" THEN
         CALL PRINTER.ON(REPORT.ID,0)
      END
      LINE.NO = 2
      IF BATCH THEN
         HEADING.LINE = "BATCH.NUMBER = ":MESSAGE.KEY
      END ELSE
         HEADING.LINE = "MESSAGE.KEY = ":MESSAGE.KEY[1,9]:'-':MESSAGE.KEY[10,99]
         IF MESSAGE.BATCHING THEN HEADING.LINE := "           Message to be batched in batch number ":R.HEAD(DE.HDR.TELEX.BATCH.NO)<1,MSG.NO>
      END
      IF DISPLAY.CODE = 'P' THEN
         IF MESSAGE.KEY[1,1] = 'D' THEN
            IF MESSAGE.KEY[1,1] = 'D' THEN HEADING.LINE = HEADING.LINE:"  MSG NO. ":MSG.NO:CR:LF:CR:LF
               ELSE HEADING.LINE = HEADING.LINE:CR:LF:CR:LF
         END ELSE HEADING.LINE = HEADING.LINE:CR:LF:CR:LF
         HEADING HEADING.LINE
      END
*
* Allow for leading LF.
*
      IF MESSAGE.KEY[1,1] = 'D' THEN
         IF CARRIER = 'TELEXF' THEN
            OUTPUT = ' ':OUTPUT          ; * Add dummy LF.
         END ELSE
            IF NETWORK = 1 THEN
               OUTPUT = OUTPUT[LEN(OUTPUT)-1]      ; * Strip leading CR.
            END ELSE
               OUTPUT = ' ':OUTPUT
            END
         END
      END ELSE
         OUTPUT = ' ':OUTPUT             ; * Add dummy LF.
      END
      CONVERT CR TO FM IN OUTPUT
      CONVERT LF TO V$SPACE IN OUTPUT
      MAX.FIELDS = COUNT(OUTPUT,FM) + 1
      IF MESSAGE.KEY[1,1] = 'D' THEN
         IF NETWORK = 1 THEN
            START.LINE = 3
         END ELSE
            START.LINE = 1
         END
      END ELSE
         IF CARRIER = 'TELEXF' THEN
            START.LINE = 6
         END ELSE
            START.LINE = 0
         END
      END
      MAX.WIDTH = 0
      GOSUB STRIP.TESTKEY
      FIRST.COLON = 1                    ; * CI_10013147 - s/e
      FOR X = 1 TO MAX.FIELDS
         IF OUTPUT<X>[1,1] = ' ' THEN OUTPUT<X> = OUTPUT<X>[2,99]
         LINE = OUTPUT<X>
*
* Insert field name after field.id
*
         IF X > START.LINE THEN
            FIRST.CHAR = LINE[1,1]       ; * CI_10013147 - s/e
            SECOND.COLON = INDEX(LINE,":",2)
            IF (FIRST.CHAR EQ ":") AND (SECOND.COLON > 0) THEN         ; * CI_10013147 - s/e
               FIELD.ID = LINE[FIRST.COLON + 1,SECOND.COLON - FIRST.COLON - 1]
               FIELD.NAME.LENGTH = 18 - LEN(FIELD.ID)
               RECORD.EXISTS = 1
* GB0000478 +
               SW.TAG = 'SW':FIELD.ID:"-":R.HEAD(DE.HDR.MESSAGE.TYPE)
               READ R.TRANS FROM F.DE.TRANSLATION,SW.TAG ELSE
                  READ R.TRANS FROM F.DE.TRANSLATION,'SW':FIELD.ID ELSE
                     IF CARRIER = 'SWIFT' THEN
                        IF FIELD.ID = "60M" THEN FIELD.ID = "60F"
                        IF FIELD.ID = "62M" THEN FIELD.ID = "62F"
                        IF FIELD.ID[3,1] = "B" THEN FIELD.ID = FIELD.ID[1,2]:"A"
                        IF FIELD.ID[3,1] = "D" THEN FIELD.ID = FIELD.ID[1,2]:"A"
                     END
                     SW.TAG = 'SW':FIELD.ID:"-":R.HEAD(DE.HDR.MESSAGE.TYPE)
                     READ R.TRANS FROM F.DE.TRANSLATION,SW.TAG ELSE
                        READ R.TRANS FROM F.DE.TRANSLATION,'SW':FIELD.ID ELSE
                           FIELD.ID = FIELD.ID[1,2]:'X'
                           SW.TAG = 'SW':FIELD.ID:"-":R.HEAD(DE.HDR.MESSAGE.TYPE)
                           READ R.TRANS FROM F.DE.TRANSLATION,SW.TAG ELSE
                              READ R.TRANS FROM F.DE.TRANSLATION,'SW':FIELD.ID ELSE RECORD.EXISTS = 0
                           END
                        END
                     END
                  END
               END
               IF RECORD.EXISTS THEN
                  IF R.TRANS<1,TRANSLATION> THEN TRANS.NAME = R.TRANS<1,TRANSLATION> ELSE
                     TRANS.NAME = R.TRANS<1,1>
                  END
                  OUTPUT<X> = LINE[1,SECOND.COLON - 1]:"/":TRANS.NAME[1,FIELD.NAME.LENGTH]
               END ELSE
                  IF CARRIER = 'TELEXF' THEN
                     IF NOT(NUM(FIELD.ID[1,1])) THEN
                        TRANS.NAME = ''
                        OUTPUT<X> = LINE[1,SECOND.COLON-1]
                     END ELSE
                        TRANS.NAME = ''
*                        OUTPUT<X> = STR(SPACE,FIELD.STARTING.POS):OUTPUT<X>
                        OUTPUT<X> = LINE[1,SECOND.COLON-1]:'/'
                     END
                  END ELSE
                     TRANS.NAME = ''
                     OUTPUT<X> = LINE[1,SECOND.COLON-1]:'/'
                  END
               END
               IF LEN(TRANS.NAME) < FIELD.NAME.LENGTH THEN
                  IF CARRIER # 'TELEXF' THEN
                     PADDING = STR(" ",FIELD.NAME.LENGTH - LEN(TRANS.NAME))
                     OUTPUT<X> = OUTPUT<X>:PADDING
                     OUTPUT<X> = OUTPUT<X>:" : ":LINE[SECOND.COLON + 1,2000]
                  END ELSE
                     IF NUM(FIELD.ID[1,1]) THEN
                        PADDING = STR(" ",FIELD.NAME.LENGTH - LEN(TRANS.NAME))
                        OUTPUT<X> = OUTPUT<X>:PADDING
                        OUTPUT<X> = OUTPUT<X>:" : ":LINE[SECOND.COLON + 1,2000]
                     END ELSE
                        OUTPUT<X> = OUTPUT<X>:": ":LINE[SECOND.COLON + 2,2000]
                     END
                  END
               END ELSE
                  OUTPUT<X> = OUTPUT<X>:" : ":LINE[SECOND.COLON + 1,2000]
               END
               FIELD.STARTING.POS = INDEX(OUTPUT<X>,":",2) + 1
            END ELSE
               IF LINE[1,2] # '++' THEN
                  OUTPUT<X> = STR(V$SPACE,FIELD.STARTING.POS):OUTPUT<X>
               END
            END
         END
         IF DISPLAY.CODE = "P" THEN PRINT OUTPUT<X>
         IF LEN(OUTPUT<X>) > MAX.WIDTH THEN MAX.WIDTH = LEN(OUTPUT<X>)
      NEXT X
*
      IF DISPLAY.CODE = 'D' THEN
*
* Message is to be displayed
*
         IF BATCH THEN
            PRINT @(5,2):"BATCH.NUMBER......":MESSAGE.KEY:
         END ELSE
            IF MESSAGE.KEY[1,1] = 'D' THEN PRINT @(5,2):'REF......... ':MESSAGE.KEY[1,9]:'-':MESSAGE.KEY[10,99]:'.':MSG.NO:
               ELSE PRINT @(5,2):'REF......... ':MESSAGE.KEY[1,9]:'-':MESSAGE.KEY[10,99]:
         END
         IF MESSAGE.BATCHING THEN PRINT @(40,2):"Message to be batched in batch no. ":R.HEAD(DE.HDR.TELEX.BATCH.NO)<1,MSG.NO>
         FOR I = 4 TO 19
            PRINT @(0,I):S.CLEAR.EOL
         NEXT I
         LINE.NO = 4
         START.LINE = 1
         WIDTH.POS = 1
         PREVIOUS.START.LINE = 1
         PREVIOUS.WIDTH.POS = 1
         NO.OF.PAGES = INT(MAX.FIELDS/16)
         IF NO.OF.PAGES <> MAX.FIELDS/16 THEN NO.OF.PAGES = NO.OF.PAGES + 1
         PAGE.NO = 1
*
* Display first screen full of the message
*
         FOR LINE.NO = 1 TO 16
*GB0100970 Increased the length of display from 79 to 104
            PRINT @(1,LINE.NO + 3):S.CLEAR.EOL:@(1,LINE.NO + 3):OUTPUT<START.LINE + LINE.NO - 1>[WIDTH.POS,104]:
         NEXT LINE.NO
         GOSUB PRINT.PAGE.NO
         START.LINE = START.LINE + 16
         RETURN.CALL = 0
*
* Allow the user to control movement around the report as follows:-
*   F7 - Left              F8 - Right           F2 - Up
*   F3 - Down              'Q' - Quit           F1 - Quit
*
         LOOP
         UNTIL RETURN.CODE DO
            PRINT @(8,22):
            INPUT ACTION:
            PRINT REMOVE.ERROR.TEXT:
            CURSOR.ERROR = ''
            BEGIN CASE
               CASE ACTION = 'Q'
                  RETURN
               CASE ACTION = F1
                  RETURN
               CASE ACTION = F2
                  IF START.LINE = 17 THEN CURSOR.ERROR = 'FIRST PAGE ALREADY DISPLAYED' ELSE
                     START.LINE = START.LINE - 32
                     PAGE.NO = PAGE.NO - 1
                  END
               CASE ACTION = F7
                  IF WIDTH.POS = 1 THEN CURSOR.ERROR = 'LEFTMOST PORTION ALREADY DISPLAYED'
                  ELSE
                     START.LINE = START.LINE - 16
                     WIDTH.POS = WIDTH.POS - 60
                  END
               CASE ACTION = F8
                  WIDTH.POS = WIDTH.POS + 60
                  IF WIDTH.POS > MAX.WIDTH THEN
                     CURSOR.ERROR = 'RIGHTMOST PORTION ALREADY DISPLAYED'
                     WIDTH.POS = PREVIOUS.WIDTH.POS
                  END ELSE START.LINE = START.LINE - 16
               CASE OTHERWISE
                  IF START.LINE > MAX.FIELDS THEN CURSOR.ERROR = 'LAST PAGE ALREADY DISPLAYED'
                     ELSE PAGE.NO = PAGE.NO + 1
            END CASE
            IF START.LINE < 1 THEN START.LINE = 1
            IF WIDTH.POS < 1 THEN WIDTH.POS = 1
            IF CURSOR.ERROR = '' THEN
               IF START.LINE > MAX.FIELDS THEN CURSOR.ERROR = 'LAST PAGE ALREADY DISPLAYED'
            END
            PREVIOUS.START.LINE = START.LINE
            PREVIOUS.WIDTH.POS = WIDTH.POS
            IF CURSOR.ERROR THEN PRINT ERROR.TEXT:FMT(CURSOR.ERROR,'60R'):
            ELSE
               FOR LINE.NO = 1 TO 16
*GB0100970 Increased the length of display from 79 to 104
                  PRINT @(1,LINE.NO + 3):S.CLEAR.EOL:@(1,LINE.NO + 3):OUTPUT<START.LINE + LINE.NO - 1>[WIDTH.POS,104]:
               NEXT LINE.NO
               GOSUB PRINT.PAGE.NO
               START.LINE = START.LINE + 16
            END
         REPEAT
*
* Reset printer to screen, if necessary
*
*
* Clear screen
*
         FOR I = 4 TO 19
            PRINT @(0,I):S.CLEAR.EOL
         NEXT I
      END
      CALL PRINTER.OFF
      RETURN
*
*************************************************************************
*
PRINT.PAGE.NO:
*
* Print page number
*
      BEGIN CASE
         CASE NO.OF.PAGES = 1
            PRINT @(63,21):'PAGE 1':S.CLEAR.EOL:
         CASE NO.OF.PAGES > PAGE.NO
            PRINT @(63,21):'PAGE ':PAGE.NO:' >>>':NO.OF.PAGES:'>>>':
         CASE OTHERWISE
            PRINT @(63,21):'PAGE ':NO.OF.PAGES:S.CLEAR.EOL:
      END CASE
      RETURN

*
* Strip off testkey if display not allowed replacing with asterisks
*
STRIP.TESTKEY:

      IF R.PARM(DE.PAR.DISPLAY.TEST.KEYS) <> "Y" THEN
         TESTKEY.POS = 0
         TESTKEY.POS = INDEX(OUTPUT,":TEST:",1)
         IF TESTKEY.POS THEN
            LEADER = OUTPUT[1,TESTKEY.POS+5]:" ********************"
            LASTER = OUTPUT[TESTKEY.POS+6,LEN(OUTPUT)]
            LASTER = LASTER[INDEX(LASTER,FM,1),LEN(LASTER)]
            OUTPUT = LEADER : LASTER
         END
      END
      RETURN
   END
