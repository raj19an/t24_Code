* Version 1 02/07/01  GLOBUS Release No.
*-----------------------------------------------------------------------------
* <Rating>1585</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DIM.TEST.CDS
*************************************************************************
*
* The patch release file defines individual patch releases which can be
* sent to clients.  Patch releases are created from one or more pifs.
* The items on each pif are used to populate the patch record, along with
* the location of each item, according to the status of the pif when it
* is entered.  Items can be removed or the location of them amended if
* necessary.  When the record is verified, the relevant records and
* programs are copied into PATCH.DATA.
*
*************************************************************************
* Modification History
*
* 26/09/02 - BG_9
*            Default workset from product
*
* 01/08/03 - TEMUTILS_BG_12
*            Rename of $RUN routines to .RUN
*
* 22/10/04 - TEMUTILS_CI_1
*            Only allow valid CD types
*
* 16/02/07 - TEMUTILS_BG_22
*            Limit id length as the list names used in CREATE.INAU.RECORDS
*            and CREATE.FILES is limited to 40 chars, and we shove REL.ATB.DIM.
*            on the front of the id and .FILES or .DATA on the end.
*
* 28/10/08 - GLOBUS_BG_100020514
*            including dimensions' core fixes which are required
*            for check-out,check-in and creating new items in DEV
*************************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_SCREEN.VARIABLES
$INSERT I_F.DIM.TEST.CDS
$INSERT I_F.PGM.FILE
$INSERT I_F.SPF
$INSERT I_F.STANDARD.SELECTION
$INSERT I_F.DIM.PARAMETER
*************************************************************************

* Call .RUN Routine and Exit if running as Phantom *

      IF PHNO THEN
REM > CALL DIM.TEST.CDS.RUN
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
REM > IF ERROR THEN GOTO MAIN.REPEAT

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

         IF E # '' THEN
            T.SEQU = 'IFLD' ; CALL ERR
         END

         IF T.SEQU NE '' THEN T.SEQU<-1> = A + 1

      REPEAT

      RETURN

*************************************************************************

PROCESS.MESSAGE:

* Processing after exiting from field input (PF5)

      IF MESSAGE = 'VAL' OR MESSAGE EQ 'VER' THEN
         MESSAGE = ''
         BEGIN CASE
*
            CASE V$FUNCTION EQ 'V'
REM > GOSUB CHECK.VERIFY                ;* Special Verify checks
               GOSUB CHECK.CHANGES       ; * look for changed field
               IF YWRITE EQ 0 AND NOT(END.ERROR) THEN
                  GOSUB CALL.$RUN        ; * update using $RUN
                  GOTO PROCESS.MESSAGE.EXIT        ; * and return to Id input
               END
*
            CASE OTHERWISE
               GOSUB AUTH.CROSS.VALIDATION         ; * Special Cross Validation
         END CASE

         IF END.ERROR THEN
            GOSUB POINT.TO.ERROR         ; * position on error field
            GOTO PROCESS.MESSAGE.EXIT    ; * return to field input
         END

         IF NOT(V$ERROR) THEN
            GOSUB BEFORE.AUTH.WRITE      ; * Special Processing before write
         END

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

      YWRITE = 0
      IF END.ERROR EQ '' THEN
         A = 1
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

      VAL.TEXT = ""
      MESSAGE = 'ERROR'

      RETURN

*************************************************************************

CALL.$RUN:

* Process the 'Work' file using the .Run Routine *

      V$FUNCTION = FUNCTION.SAVE

*
      CALL DIM.TEST.CDS.RUN   ; * BG_12

      TEXT = ''

      IF V$FUNCTION EQ 'B' THEN
         V$FUNCTION = 'V'
      END

      RETURN

*************************************************************************
*
*
*************************************************************************
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:

* Validation and changes of the ID entered.  Set ERROR to 1 if in error.

      RETURN
                                         ; *       by output text)

*************************************************************************

CHECK.RECORD:

* Validation and changes of the Record.  Set ERROR to 1 if in error.


      RETURN

*************************************************************************

CHECK.FIELDS:

      E = ''

*
* Default REQUEST type (either to the default REQUEST type from DIM.PARAMETER for
* the first value; to the previous value for subsequent values)
*
      IF AF = TS.TCD.REQUEST.TYPE THEN
         IF AV = 1 AND COMI = '' THEN
            COMI = DEFAULT.REQUEST.TYPE
         END
*
         IF COMI = '' AND AV <> 1 AND R.NEW(TS.TCD.REQUEST.TYPE)<1,AV> = '' THEN COMI = R.NEW(TS.TCD.REQUEST.TYPE)<1,AV-1>
      END
*
* Default product
*
      IF AF = TS.TCD.REQUEST.PRODUCT THEN
         IF COMI = '' THEN
            COMI = DEFAULT.PRODUCT
         END
      END
*
* Default work set
*
      IF AF = TS.TCD.PROJECT THEN
         IF COMI = '' THEN
            COMI = DEFAULT.PROJECT
         END ELSE
            IF INDEX(COMI,':',1) = 0 THEN
* BG_9 s
               DEF.PROD = R.NEW(TS.TCD.REQUEST.PRODUCT)
               IF DEF.PROD = '' THEN
                  DEF.PROD = DEFAULT.PRODUCT
               END
               COMI = DEF.PROD:':':COMI
* BG_9 e
            END
         END
      END
*
END.CHECK.FIELDS:
*
      RETURN

*************************************************************************

AUTH.CROSS.VALIDATION:

*
* Default REQUEST type (either to the default REQUEST type from DIM.PARAMETER for
* the first value; to the previous value for subsequent values)
*
      MAX.VALUES = DCOUNT(R.NEW(TS.TCD.REQUEST.TYPE),VM)
      IF MAX.VALUES = 0 THEN MAX.VALUES = 1
      FOR AV = 1 TO MAX.VALUES
*
         IF R.NEW(TS.TCD.REQUEST.TYPE)<1,AV> = '' THEN
            IF AV = 1 THEN
               R.NEW(TS.TCD.REQUEST.TYPE)<1,AV> = DEFAULT.REQUEST.TYPE
            END ELSE
               R.NEW(TS.TCD.REQUEST.TYPE)<1,AV> = R.NEW(TS.TCD.REQUEST.TYPE)<1,AV-1>
            END
         END
      NEXT AV
*
* Default product
*
      IF R.NEW(TS.TCD.REQUEST.PRODUCT) = '' THEN
         R.NEW(TS.TCD.REQUEST.PRODUCT) = DEFAULT.PRODUCT
      END
*
* Default workset directory if necessary
*
      IF R.NEW(TS.TCD.PROJECT) = '' THEN
         R.NEW(TS.TCD.PROJECT) = DEFAULT.PROJECT
      END ELSE
         IF INDEX(R.NEW(TS.TCD.PROJECT),':',1) = 0 THEN
* BG_9 s
            DEF.PROD = R.NEW(TS.TCD.REQUEST.PRODUCT)
            IF DEF.PROD = '' THEN
               DEF.PROD = DEFAULT.PRODUCT
            END
            R.NEW(TS.TCD.PROJECT) = DEF.PROD:':':R.NEW(TS.TCD.PROJECT)
* BG_9 e
         END
      END

      RETURN

*************************************************************************

CHECK.REVERSAL:


      RETURN

*************************************************************************

CHECK.VERIFY:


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
         E = 'FUNCTION NOT ALLOWED FOR THIS APPLICATION'
         CALL ERR
         V$FUNCTION = ''
      END

      RETURN

*************************************************************************

INITIALISE:

*
* Perform initialisation
*
* Set up defaults for Project, product and Request type from DIM.PARAMETER
*
      CALL F.READ('F.DIM.PARAMETER','SYSTEM',R.DIM.PARAMETER,F.DIM.PARAMETER,ERR.MSG)
      DEFAULT.PROJECT = R.DIM.PARAMETER<TS.DIM.PROJECT>
      IF DEFAULT.PROJECT = '' THEN
         DEFAULT.PROJECT = 'GLOBUS:':R.SPF.SYSTEM<SPF.CURRENT.RELEASE>
      END
*
      DEFAULT.PRODUCT = FIELD(DEFAULT.PROJECT,':',1)
*
      DEFAULT.REQUEST.TYPE = R.DIM.PARAMETER<TS.DIM.DEFAULT.REQUEST.TYPE>
      IF DEFAULT.REQUEST.TYPE = '' THEN DEFAULT.REQUEST.TYPE = 'BG'

      RETURN


*

*************************************************************************

DEFINE.PARAMETERS:* SEE 'I_RULES' FOR DESCRIPTIONS *


      MAT F = "" ; MAT N = "" ; MAT T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""

      ID.F = "ID" ; ID.N = "20" ; ID.T = "A"    ; * BG_22

      Z = 0

      Z += 1 ; F(Z) = "REQUEST.PRODUCT" ; N(Z) = "30..C" ; T(Z) = "A"
      Z += 1 ; F(Z) = "XX<REQUEST.TYPE" ; N(Z) = "5..C" ; T(Z)<2> = "BG_CI_EN_EF"    ; * CI_1
      Z += 1 ; F(Z) = "XX>REQUEST.NUMBER" ; N(Z) = "25.1" ; T(Z) = "ANY"
      Z += 1 ; F(Z) = "PROJECT" ; N(Z) = "30..C" ; T(Z) = "A"
      Z += 1 ; F(Z) = "XX<RESTORED.USER" ; N(Z) = "35" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
      Z += 1 ; F(Z) = "XX-RESTD.RELEASE" ; N(Z) = "20" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
      Z += 1 ; F(Z) = "XX-RESTD.DATE" ; N(Z) = "35" ; T(Z) = "D" ; T(Z)<3> = 'NOINPUT'
      Z += 1 ; F(Z) = "XX-RESTD.TIME" ; N(Z) = "35" ; T(Z) = "" ; T(Z)<3> = 'NOINPUT'
      Z += 1 ; F(Z) = "XX>XX.ITEMS" ; N(Z) = "35" ; T(Z) = "A" ; T(Z)<3> = 'NOINPUT'
      Z += 1 ; F(Z) = "RESERVED.8" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.7" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.6" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.5" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.4" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.3" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.2" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"
      Z += 1 ; F(Z) = "RESERVED.1" ; N(Z) = "" ; T(Z)<3> = "NOINPUT"

      V = Z + 9

      RETURN

*************************************************************************

   END

