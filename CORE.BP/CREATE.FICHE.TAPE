*-----------------------------------------------------------------------------
* <Rating>2510</Rating>
*-----------------------------------------------------------------------------
* Version 11 07/06/01  GLOBUS Release No. 200508 30/06/05

      SUBROUTINE CREATE.FICHE.TAPE
*
* 28.10.93 - GB9301334
*            Add 3 new fields, "SELECTION" and 2 "RESERVED" fields.
*            "SELECTION" is a Multivalue field that can be used to
*            specify any Selection criteria so that separate
*            Microfiche cycles can be done.
*
* 04-01-94 - GB9301628
*            Allow Globus link to Oplink archiving package
*
* 18-01-94 - GB9400059
*            Create a separate Oplink program from Tape$run
*
* 28-01-94 - GB9400110
*            New program link for reports only
*
* 24.02.94 - GB9400199
*            Correct bug where DELIV.SORT.FLD was looking at dictionary
*            of DE.O.HEADER instead of FICHE.DE.HEADER (pete).
*
* 24/2/98 - GB9800163
*           Allow the tape unit to be null.
*           DENSITY option is no longer valid
*
* 23/08/02 - GLOBUS_EN_10001028
*          Conversion Of all Error Messages to Error Codes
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
************************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_SCREEN.VARIABLES
$INSERT I_F.REPORT.CONTROL
$INSERT I_F.CREATE.FICHE.TAPE
$INSERT I_F.STANDARD.SELECTION
*************************************************************************

* Call $RUN Routine and Exit if running as Phantom *

      IF PHNO THEN
         CALL CREATE.FICHE.TAPE.RUN
         GOTO V$EXIT
      END

*************************************************************************

      GOSUB DEFINE.PARAMETERS

      IF LEN(V$FUNCTION) GT 1 THEN
         GOTO V$EXIT
      END

      CALL MATRIX.UPDATE

      GOSUB INITIALISE                   ; * Special Initialising

*************************************************************************

* Main Program Loop

      LOOP

         CALL RECORDID.INPUT

      UNTIL MESSAGE = 'RET' DO

         V$ERROR = ''

         IF MESSAGE = 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION         ; * Special Editing of Function

            IF V$FUNCTION EQ 'L' THEN
               CALL FUNCTION.DISPLAY
               V$FUNCTION = ''
            END
            IF V$FUNCTION EQ 'V' THEN
               FILE.TYPE = "I"
            END

         END ELSE

            GOSUB CHECK.ID               ; * Special Editing of ID
            IF V$ERROR THEN GOTO MAIN.REPEAT

            CALL RECORD.READ

            IF MESSAGE = 'REPEAT' THEN
               GOTO MAIN.REPEAT
            END

            CALL MATRIX.ALTER

            GOSUB CHECK.RECORD           ; * Special Editing of Record
            IF V$ERROR THEN GOTO MAIN.REPEAT

REM > GOSUB PROCESS.DISPLAY             ;* For Display applications

            LOOP
               GOSUB PROCESS.FIELDS      ; * ) For Input
               GOSUB PROCESS.MESSAGE     ; * ) Applications
            WHILE MESSAGE = 'ERROR' DO REPEAT

         END

MAIN.REPEAT:
      REPEAT

V$EXIT:
      RETURN                             ; * From main program

*************************************************************************
*                      S u b r o u t i n e s                            *
*************************************************************************

PROCESS.FIELDS:

* Input or display the record fields.

      LOOP

         IF SCREEN.MODE EQ 'MULTI' THEN
            IF FILE.TYPE EQ 'I' THEN
               CALL FIELD.MULTI.INPUT
            END ELSE
               CALL FIELD.MULTI.DISPLAY
            END
         END ELSE
            IF FILE.TYPE EQ 'I' THEN
               CALL FIELD.INPUT
            END ELSE
               CALL FIELD.DISPLAY
            END
         END

      UNTIL MESSAGE <> "" DO

         GOSUB CHECK.FIELDS              ; * Special Field Editing

         IF T.SEQU NE '' THEN T.SEQU<-1> = A + 1

      REPEAT

      RETURN

*************************************************************************

PROCESS.MESSAGE:

* Processing after exiting from field input (PF5)

      IF MESSAGE = 'VAL' OR MESSAGE EQ 'VER' THEN
         MESSAGE = ''
         BEGIN CASE
            CASE V$FUNCTION EQ 'R'
               END.ERROR = ""
REM > GOSUB CHECK.REVERSAL              ;* Special Reversal checks
            CASE V$FUNCTION EQ 'V'
               GOSUB CHECK.VERIFY        ; * Special Verify checks
               GOSUB CHECK.CHANGES       ; * look for changed field
               IF END.ERROR = "" THEN
                  IF YWRITE EQ 0 THEN
                     GOSUB CALL.$RUN     ; * update using $RUN
                     GOTO PROCESS.MESSAGE.EXIT     ; * and return to Id input
                  END
               END
            CASE OTHERWISE
REM > GOSUB AUTH.CROSS.VALIDATION       ;* Special Cross Validation
         END CASE

         IF END.ERROR THEN
            GOSUB POINT.TO.ERROR         ; * position on error field
            GOTO PROCESS.MESSAGE.EXIT    ; * return to field input
         END

REM > IF NOT(ERROR) THEN
REM > GOSUB BEFORE.AUTH.WRITE           ;* Special Processing before write
REM > END

         IF NOT(V$ERROR) THEN
            CALL AUTH.RECORD.WRITE

            IF MESSAGE <> "ERROR" THEN
REM > GOSUB AFTER.AUTH.WRITE            ;* Special Processing after write

               IF V$FUNCTION EQ 'V' THEN
                  GOSUB CALL.$RUN
               END

            END

         END

      END

PROCESS.MESSAGE.EXIT:

      RETURN

*************************************************************************

PROCESS.DISPLAY:

* Display the record fields.

      IF SCREEN.MODE EQ 'MULTI' THEN
         CALL FIELD.MULTI.DISPLAY
      END ELSE
         CALL FIELD.DISPLAY
      END

      RETURN

*************************************************************************

CHECK.CHANGES:

      IF END.ERROR EQ '' THEN
         YWRITE = 0 ; A = 1
         LOOP UNTIL A GT V OR YWRITE DO
            IF R.NEW(A) NE R.OLD(A) THEN YWRITE = 1 ELSE A += 1
         REPEAT
      END

      RETURN

*************************************************************************

POINT.TO.ERROR:

      IF END.ERROR EQ 'Y' THEN
         P = 0 ; A = 1
         LOOP UNTIL T.ETEXT<A> NE '' DO
            A += 1
         REPEAT
         T.SEQU = A
         IF SCREEN.MODE EQ 'SINGLE' THEN
            PRINT S.BELL:
            IF INPUT.BUFFER[1,LEN(C.F)] EQ C.F THEN
               INPUT.BUFFER = INPUT.BUFFER[LEN(C.F) + 2,99]
                                         ; * cancel C.F function after C.W usage
                                         ; * (+2 for space separator)
            END
         END ELSE
            E = T.ETEXT<A>
            CALL ERR
         END
      END ELSE
         T.SEQU = 'ACTION' ; E = END.ERROR ; L = 22
         CALL ERR
      END

      PRINT @(63,21): S.CLEAR.EOL:
      VAL.TEXT = ""
      MESSAGE = 'ERROR'

      RETURN

*************************************************************************

CALL.$RUN:

* Process the 'Work' file using the $Run Routine *
* GB9400059 - GB9400110

      V$FUNCTION = FUNCTION.SAVE

      CALL CREATE.FICHE.TAPE.RUN
*
      IF E THEN                          ; * Error msg returned
         L = 22                          ; * Line number to pos
         CALL ERR                        ; * Display error msg
         E = ''                          ; * Reset error flag
      END

      IF V$FUNCTION EQ 'B' THEN
         V$FUNCTION = 'V'
      END

      RETURN

*************************************************************************
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:

* Validation and changes of the ID entered.  Set ERROR to 1 if in error.

      PRINT @(0,L1ST-3):S.CLEAR.EOL:     ; * clear 2nd line (may be occupied
                                         ; *       by output text)

      RETURN

*************************************************************************

CHECK.RECORD:

* Validation and changes of the Record.  Set ERROR to 1 if in error.

*
      AF = CFT.DELIV.SORT.FLD            ; * Delivery sort field numbers
      GOSUB SET.UP.DICT.ENRI             ; * Setup dict fld enrichments for delivery sort fields

      RETURN

*************************************************************************

CHECK.FIELDS:
*
      BEGIN CASE
*
         CASE AF = CFT.DELIV.SORT.FLD    ; * Delivery sort field number
            IF COMI NE '' THEN           ; * Something entered
               DFIELD.NUMBER = COMI      ; * Dict field number
               GOSUB GET.DICT.FIELD.NAME           ; * Get corresponding dict field name
               IF DFIELD.NAME.ENRI NE '' THEN COMI.ENRI = DFIELD.NAME.ENRI       ; * Return dict fld name as enrichment
               ELSE                      ; * Field not found
                  E ='EB.CFT.FLD.NOT.ON.DICTIONARY'
                  CALL ERR
                  T.SEQU = 'IFLD'        ; * Force re-input of field
               END
            END
         CASE AF=CFT.SELECTION
            SELECTION=COMI
            VMC=DCOUNT(R.NEW(CFT.SELECTION),VM)
            GOSUB SELECTION.VAL
* GB9400110
         CASE AF = CFT.TAPE.CONTENTS
            IF COMI THEN
               IF R.NEW(CFT.TAPE.CREATE) THEN
                  IF COMI NE 'REPORTS' THEN
                     E = "EB.CFT.FLD.EQUAL.REPORTS":FM:CFT.TAPE.CONTENTS
                     CALL ERR
                     T.SEQU = 'IFLD'     ; * Force re-input of field
                  END
               END
            END
         CASE AF = CFT.TAPE.CREATE
            IF COMI THEN
               IF R.NEW(CFT.TAPE.CONTENTS) NE 'REPORTS' THEN
                  E = "EB.CFT.FLD.EQUAL.REPORTS":FM:CFT.TAPE.CONTENTS
                  CALL ERR
                  T.SEQU = 'IFLD'        ; * Force re-input of field
               END
            END
      END CASE
*
      RETURN

*************************************************************************
SELECTION.VAL:
      IF SELECTION='' THEN
         ER = ""
         IF AV > 1 OR VMC > 1 THEN ER='INPUT MISSING'
      END
      RETURN
*
************************************************************

AUTH.CROSS.VALIDATION:


      RETURN

*************************************************************************

CHECK.REVERSAL:


      RETURN

*************************************************************************

CHECK.VERIFY:
*
* GB9400059
      IF NOT(R.NEW(CFT.TAPE.CREATE)) THEN
         GOSUB CHECK.UNIT                ; * Check tape unit
      END
* GB9400110
      AF = CFT.TAPE.CONTENTS
      IF R.NEW(CFT.TAPE.CREATE) THEN
         IF R.NEW(AF) NE 'REPORTS' THEN
            ETEXT ="EB.CFT.ENT.REPORTS.CONTENTS"
            CALL STORE.END.ERROR
         END
      END
*
* Check new cycle name and details are specified if no previous cycle
* has been saved before.
*
      AF = CFT.NEW.CYCLE.NAME            ; * New cycle name
      IF (R.NEW(AF) = '') AND (R.NEW(CFT.LAST.CYCLE.NAME) = '') THEN   ; * No previous cycle name
         ETEXT ='EB.CFT.CYCLE.NAME.MISS'
         CALL STORE.END.ERROR
      END
*
      AF = CFT.CUT.OFF.DATE              ; * Cut off date
      IF (R.NEW(AF) = '') AND (R.NEW(CFT.LAST.CUT.OFF.DATE) = '') THEN           ; * No previous cut off date
         ETEXT ='EB.CFT.CUT.OFF.DATE.MISS'
         CALL STORE.END.ERROR
      END
*
      AF = CFT.CUT.OFF.TIME              ; * Cut off time
      IF (R.NEW(AF) = '') AND (R.NEW(CFT.LAST.CUT.OFF.TIME) = '') THEN           ; * No previous cut off time
         ETEXT ='EB.CFT.CUT.OFF.TIME.MISS'
         CALL STORE.END.ERROR
      END
*
*
      VMC=DCOUNT(R.NEW(CFT.SELECTION),VM)
      FOR AV=1 TO VMC
         SELECTION=R.NEW(CFT.SELECTION)<1,AV>
         GOSUB SELECTION.VAL
         ER = ''
         IF ER THEN ETEXT=ER ; AF=CFT.SELECTION ; CALL STORE.END.ERROR ; ER=''
      NEXT AV
*
      RETURN

*************************************************************************

AFTER.AUTH.WRITE:


      RETURN

*************************************************************************

BEFORE.AUTH.WRITE:


      RETURN

*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

      FUNCTION.SAVE = V$FUNCTION
      IF V$FUNCTION EQ "B" THEN
         V$FUNCTION = "V"
         ID.ALL = ""
      END
      IF INDEX('ADEFQ',V$FUNCTION,1) THEN
         E ='EB.CFT.FUNT.NOT.ALLOWED.APP'
         CALL ERR
         V$FUNCTION = ''
      END

      RETURN

*************************************************************************

INITIALISE:
*
*
      F.STANDARD.SELECTION = ''
      CALL OPF('F.STANDARD.SELECTION',F.STANDARD.SELECTION)
*
* Set up a list of F.FICHE.DE.HEADER field names and numbers.
*
      GOSUB DICT.SELECTION
*
      RETURN

*************************************************************************

DEFINE.PARAMETERS:* SEE 'I_RULES' FOR DESCRIPTIONS *


      MAT F = "" ; MAT N = "" ; MAT T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*
* Field names
*
      ID.F = 'FICHE'
      F(1) = 'TAPE.UNIT'
      F(2) = 'RESERVED.2'
      F(3) = 'TAPE.CONTENTS'
      F(4) = 'FICHE.TITLE'
      F(5) = 'XX.DELIV.SORT.FLD'
      F(6) = 'NEW.CYCLE.NAME'
      F(7) = 'CUT.OFF.DATE'
      F(8) = 'CUT.OFF.TIME'
      F(9) = 'LAST.CYCLE.NAME'
      F(10) = 'LAST.CUT.OFF.DATE'
      F(11) = 'LAST.CUT.OFF.TIME'
      F(12) = 'XX.SELECTION'
      F(13) = 'XX.XX.TAPE.CREATE'
      F(14) = 'RESERVED.1'
*
      V = 23                             ; * Number of fields + 9

*
* Max & Min length of each field
*
      ID.N = '10.1'
      N(1) = '2'
      N(2) = '1'
      N(3) = '8.1.C'
      N(4) = '28.1'
      N(5) = '3..C'
      N(6) = '20'
      N(7) = '11'
      N(8) = '05'
      N(9) = N(6)
      N(10) = N(7)
      N(11) = N(8)
      N(12) = '35..C'
      N(13) = ' 50..C'
      N(14) = '1'
*
* Additional checks on fields
*
      ID.T = 'A'
      T(1) = '':FM:'0...99'
      T(2)<3> = 'NOINPUT'
      T(3) = '':FM:'BOTH_DELIVERY_REPORTS'
      T(4) = 'A'
      T(5) = '':FM:'0...999'
      T(6) ='A'
      T(7) = 'D'
      T(8) = '':FM:FM:FM:'R##:##':FM:'C'
      T(9) = T(6)
      T(9)<3> = 'EXTERN'
      T(10) = T(7)
      T(10)<3> = 'EXTERN'
      T(11) = T(8)
      T(11)<3> = 'EXTERN'
      T(12) = 'A'
      T(13) = 'ANY'
      T(14)<3> = 'NOINPUT'
*
*
      RETURN

*
*
************************************************************************
*
* Routine to select all the fields in the dictionary file F.DE.O.HEADER
* and setup a list of the field names &  numbers.
*
* Output: DFIELD.NAMES.LIST - List of dictionary field names
*         DFIELD.NUMS.LIST - Corresponding dictionary field number
*                           relating to field name
*
************************************************************************
*
DICT.SELECTION:
*
      DFIELD.NAMES.LIST = ''             ; * List of dict field names
      DFIELD.NUMS.LIST = ''              ; * List of dict field numbers
*
      FLD.IDX = 0                        ; * Pointer to field names/numbers list
*
      R.STANDARD.SELECTION = ''
      CALL F.READ('STANDARD.SELECTION','FICHE.DE.HEADER',R.STANDARD.SELECTION,F.STANDARD.SELECTION,ETEXT)
*
* Read each field name in Standard Selection record and pick out.
* the data field names & their corresponding field numbers
*
      FIELD.NAMES = R.STANDARD.SELECTION<SSL.SYS.FIELD.NAME>
      FIELD.TYPES = R.STANDARD.SELECTION<SSL.SYS.TYPE>
      FIELD.NUMBERS = R.STANDARD.SELECTION<SSL.SYS.FIELD.NO>
*
      IF R.STANDARD.SELECTION<SSL.USR.FIELD.NAME> THEN
         FIELD.NAMES := @VM:R.STANDARD.SELECTION<SSL.USR.FIELD.NAME>
         FIELD.TYPES := @VM:R.STANDARD.SELECTION<SSL.USR.TYPE>
         FIELD.NUMBERS := @VM:R.STANDARD.SELECTION<SSL.USR.FIELD.NO>
      END
      FIELD.COUNT = DCOUNT(FIELD.NAMES,@VM)
      FOR CT = 1 TO FIELD.COUNT
         FLD.NAME = FIELD.NAMES<1,CT>
*
         IF FIELD.TYPES<1,CT> = 'D' THEN           ; * Data item
            FLD.IDX += 1
            DFIELD.NAMES.LIST<FLD.IDX> = FLD.NAME  ; * Store field name
            DFIELD.NUMS.LIST<FLD.IDX> = FIELD.NUMBERS<1,CT>  ; * Store field number
         END
      NEXT CT
*
      RETURN
*
*
************************************************************************
*
* Routine to set up the enrichments for the delivery sort fields
* specified prior to displaying the record.
*
* Input:  AF - Current field number
*         R.NEW - Record read from file
*
* Output: T.ENRI - Dynamic array of dictionary enrichments
*                  to be displayed alongside corresponding fields.
*
************************************************************************
*
SET.UP.DICT.ENRI:
*
      FIELD.NUMS = R.NEW(AF)             ; * Data file field numbers
      NUM.VALS = DCOUNT(FIELD.NUMS,VM)   ; * Number of values in field
*
      FOR AV = 1 TO NUM.VALS             ; * Loop thru all values in this field
         DFIELD.NUMBER = FIELD.NUMS<1,AV>          ; * Field number for dictionary
         GOSUB GET.DICT.FIELD.NAME       ; * Get assoc dict field name for fld number
         IF DFIELD.NAME.ENRI NE '' THEN  ; * Got a field name enrichment
*
* Determine the screen position for the field & use this
* to index the T.ENRI dynamic array. This ensures that the enrichment
* is displayed alongside the correct field on the screen.
*
            POS.FOUND = 1                ; * Set screen pos found flag
            LOCATE AF:'.':AV IN T.FIELDNO<1> SETTING SCREEN.POS ELSE POS.FOUND = 0
*
            IF POS.FOUND THEN T.ENRI<SCREEN.POS> = DFIELD.NAME.ENRI    ; * Store enrichment for this field
*
         END
      NEXT AV
*
      RETURN
*
*
************************************************************************
*
* Routine to return the dictionary field name for the corresponding
* dictionary field number.
*
* Input:  DFIELD.NUMBER - Dictionary field number
*
* Output: DFIELD.NAME.ENRI - Corresponding dictionary field name
*
*************************************************************************
*
GET.DICT.FIELD.NAME:
*
      DFIELD.NAME.ENRI = ''              ; * Reset dictionary field name
*
      DICT.FLD.FOUND = 1                 ; * Set dict field found flag
      LOCATE DFIELD.NUMBER IN DFIELD.NUMS.LIST<1> SETTING NUM.POS ELSE DICT.FLD.FOUND = 0
*
      IF DICT.FLD.FOUND THEN DFIELD.NAME.ENRI = DFIELD.NAMES.LIST<NUM.POS>       ; * Return field name enrichment
*
      RETURN
*
*
************************************************************************
*
* Routine to check the tape unit and density specified.
*
* Variables:
*   Input:
*     R.NEW     - Record array.
*
*   Output:
*     ETEXT     - Message stored via store.end.error routine
*
************************************************************************
*
*
CHECK.UNIT:
*
*
* Ensure the tape unit is assignable
*
      AF = CFT.TAPE.UNIT                 ; * Check tape unit field
      TAPE.UNIT = R.NEW(AF)
*
      IF TAPE.UNIT THEN
         NDMTU = 'MTU 0000':TAPE.UNIT    ; * UniVerse helptext specifies only two 0s, not four, but this seems to work, so I've left it unchanged!
      END ELSE NDMTU = ''
*
      PRINT @(10,22):                    ; * Pos cursor for unsuppressable err msgs
*
      CALL !HUSHIT(1)                    ; * Suppress scrn output
      TAPE.UNIT.ASSIGNED = 0
      EXECUTE 'T.ATT ':NDMTU             ; *  Try and assign tape unit
      IF @SYSTEM.RETURN.CODE = 0 THEN TAPE.UNIT.ASSIGNED = 1           ; * Ok assigned
      CALL !HUSHIT(0)                    ; * Screen output on
*
      IF NOT(TAPE.UNIT.ASSIGNED) THEN    ; * Tape unit not assigned
         ETEXT ="EB.CFT.CANT.ASSIGN.TAPE.UNIT"
         CALL STORE.END.ERROR
      END
*
      IF TAPE.UNIT.ASSIGNED THEN         ; * Tape unit assigned
* Check if tape can be rewound
         EXECUTE 'T.REW ':NDMTU
         IF @SYSTEM.RETURN.CODE <> 0 THEN
            AF = CFT.TAPE.UNIT           ; * Set to position error msg
            ETEXT ="EB.CFT.ERROR.REWINDING.TAPE"
            CALL STORE.END.ERROR
         END ELSE
*
            CALL !HUSHIT(1)              ; * Suppress tty output
            EXECUTE 'T.DET ':NDMTU       ; * Unassign tape unit
            CALL !HUSHIT(0)              ; * Tty output on again
*
         END
      END
*
*
      RETURN

   END

