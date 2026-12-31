* Version 30 22/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>13638</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DE.FORMAT.SWIFT
*
* DE.FORMAT.SWIFT - Contains the formatting rules for formatting SWIFT
* messages
*
**  09/04/92 - GB9200215
**             Allow multiple conversions for a SWIFT field. If a field is
**             prefixed by SW- and has a SWIFT conversion, take the data
**             as the SWIFT ADDRESS and use option A. Add a new conversion
**             CSW which requires the SWIFT address only to be present for
**             the customer number.
*
**  26/07/93 - GB9301233
**             Allow the conversion CUS*SHORT to show only the customer
**             short name from the DE.ADDRESS record.
**
*   20/10/93 - GB9301395
*              Add a new type of CONVERSION which is any valid UniVerse
*              FMT command. This will be specified by "FMT,<Format>".
*              This will enable padding of Fields to a certain no. of
*              characters.
*
**  17/11/94 - GB9400784
**             Add a new type of conversion for retrieving a national
**             clearing system code from the AGENCY file. The format
**             for this is 'AGENT*field containing customer number for
**             reading AGENCY file*field containing currency of the
**             message' (e.g. 'AGENT*ACCT WITH BANK CUS*CURRENCY').
**             The two fields after AGENT* must exist on the DE.MESSAGE
**             file for the corresponding message type.
*
** 27/08/96 - GB9601161
**            aAllow definition of a called subroutine as a conversion
**            Allow MULTIPLE to contain a field name whihc forms a multi
**            association with current field
**
** 07/04/98 - GB9800349
**            New conversion type of ERI, must have associated amount
**            field. Euro Information on Swift Messages.
**
* 12/07/2000 - GB0001789
*            - Statement of Holdings. Post MT571 SWIFT messages for depositories.
*              'NB.PARTS' new conversion code.
*
* 23/11/00 - GB0002927
*            A new conversion - "NOTAG" was added to process blank S.W.I.F.T.
*            Tags.
* 10/04/01 - GB0101322
*            For SWIFT2001 new conversion "TIME.CET" is added
*
* 19/06/01 - GB0101720
*            Remove the test regarding the subsequence inside a sequence for
*            inward swift message
*
* 24/09/02 - GLOBUS_EN_10001221
*          Conversion Of all Error Messages to Error Codes
*
* 26/09/02 - GLOBUS_EN_10001244
*            To handle the User Defined fields in Message and Mapping
*            When validating field name, extra validation made to check
*            whether the field exists in the user fields on the message
*            record.Validating for calculation - if the field name is not
*            in System fields then check if present in USER field and
*            if present , get the corresponding  data for checking
*            dependency,calculation, conversions.
*
* 20/12/02 - GLOBUS_CI_10005706
*            DE.FORMAT.SWIFT does not accept Conversion routine
*
* 01/02/03 - EN_10001616
*            Supporting 103+ and 103 extended remittance in FT
*            Two new fields USER.BLOCK and USER.FIELD are added.
*
* 21/02/03 - BG_100003547
*            User block should be valid against valid values as well as
*            null check.User field should valid against DE.MESSAGE field
*
* 08/10/03 - CI_10013302
*            User block and user field are allowed to input for all messages
*
* 08/04/09 - EN_10004036
*            Swift 2009 Changes
*            MESSAGE.TYPE field must be alphanumeric as MT202C and MT205C message
*            types are introduced
*            REF : SAR-2008-12-19-0007
*
* 25/05/09 - CI_10063115
*            Unwanted space in Tag36 of MT103.
*            Conversions TRIMB and TRIMF are introduced to remove unwanted trailing and
*            leading spaces.
*            REF : HD0917303
*************************************************************************
REM "EXAMPLE",840822-001,"MAINPGM"
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.DE.MESSAGE
$INSERT I_F.DE.TRANSLATION
$INSERT I_F.DE.FORMAT.SWIFT
$INSERT I_F.DE.HEADER
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/EXAMPLE/.../G9999')
*========================================================================
      DIM R.MSG(20)
      MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
      MAT CHECKFILE = "" ; MAT CONCATFILE = ""
      ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
*
      ID.F = 'ID'
      ID.N = '14.3'
      ID.T<1> = 'A'
      ID.CHECKFILE = ''
      ID.CONCATFILE = 'AR'
*
      F(1) = 'XX.LL.DESCRIPTION' ; N(1) = '35.3'
      F(2) = 'MESSAGE TYPE' ; N(2) = '4'  ;* MESSAGE.TYPE field length increased to 4
      F(3) = 'XX<FIELD TAG' ; N(3) = '3..C'
      F(4) = 'XX-FIELD NAME' ; N(4) = '18.1.C'
      F(5) = 'XX-XX.CONVERSION' ; N(5) = '50..C'
      F(6) = 'XX-CALCULATION' ; N(6) = '7..C'
      F(7) = 'XX-MULTIPLES' ; N(7) = '18..C'
      F(8) = 'XX-INWARD ROUTINE' ; N(8) = '2..C'
      F(9) = 'XX-OUTWARD ROUTINE' ; N(9) = '2..C'
      F(10) = 'XX>HEADER NAME' ; N(10) = '18..C'
      F(11) = 'XX.HEADER POSITION' ; N(11) = '3'
      F(12) = 'XX<USER.BLOCK' ; N(12) = '12'
      F(13) = 'XX>USER.FIELD' ; N(13) = '16'
*
*
      V = 22                             ; * number of fields - 2 User fields are added
*
*
      T(1)<1> = 'A'
      T(2)<1> = 'A' ;* MESSAGE.TYPE accepts Alphanumeric characters
      T(3)<1> = 'S'
      T(4)<1> = 'A'
      T(5)<1> = 'A'
      T(6)<1> = 'A'
      T(7) = "A"
      T(8)<1> = '' ; T(8)<2> = 'Y_NO'
      T(9)<1> = '' ; T(9)<2> = 'Y_NO'
      T(10)<1> = '' ; T(10)<2> = 'DESTINATION_ACCOUNT_CUSTOMER_COMPANY_VALUE.DATE_CURRENCY_AMOUNT_TRANS.REF_CSW'
      T(11)<1> = '' ; T(11)<3> = 'NOINPUT'
      T(12)<1> = '' ; T(12)<2> = 'SERVICE.ID_BNK.PRIORITY_MUR_VALID.FLAG_PAY.REL.INF'
      T(13)<1> = 'A'
*
*
*========================================================================
      IF LEN(V$FUNCTION) > 1 THEN RETURN
*
      OPEN "VOC" TO VOC ELSE
         TEXT = "UNABLE TO OPEN VOC"
         CALL FATAL.ERROR("DE.FORMAT.SWIFT")
      END
*
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
      CALL MATRIX.UPDATE
      F.DE.MESSAGE = ''
      CALL OPF("F.DE.MESSAGE",F.DE.MESSAGE)
*
* Setup valid conversion codes
*
      CONV = ''
      CONV<1> = 'DATE'
      CONV<2> = 'CUS'
      CONV<3> = 'CUSTOMER'
      CONV<4> = 'AMT'
      CONV<5> = 'AMOUNT'
      CONV<6> = 'ACC'
      CONV<7> = 'ACCOUNT'
      CONV<8> = 'TAG'
      CONV<9> = 'PAGE.NO'
      CONV<10> = 'TRANS'
      CONV<11> = 'CRLF'
      CONV<12> = 'CUS*FULL'
      CONV<13> = 'CUSTOMER*FULL'
      CONV<14> = '/'
      CONV<15> = "CSW"
      CONV<16> = "//"
      CONV<17> = "CUS*SHORT"
      CONV<18> = "ERI"
      CONV<19> = "NB.PARTS"
      CONV<20> = "NOTAG"
      CONV<21> = "TIME.CET"
      CONV<22> = "TRIMB"    ;* To trim trailing spaces
      CONV<23> = "TRIMF"    ;* To trim leading spaces

*------------------------------------------------------------------------
ID.INPUT:
      CALL RECORDID.INPUT
      IF MESSAGE = "RET" THEN RETURN
* return to PGM.SELECTION
      IF MESSAGE = "NEW FUNCTION" THEN
*========================================================================
REM "CHECK FUNCTION:
         IF V$FUNCTION = "V" THEN
            E = "DE.DFS.NO.FUNT.APP" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
         END
*========================================================================
         IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
         END
         GOTO ID.INPUT
      END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
*========================================================================
*
* VALIDATE KEY
*
* Must be message-type.application-format.format.  Format is optional
*
      DOT1 = INDEX(COMI,'.',1)
      DOT2 = INDEX(COMI,'.',2)
      DOT3 = INDEX(COMI,'.',3)
*
      IF DOT3 THEN
         E ='DE.DFS.ENT.MSGTYPE.APPFORMAT.FORMAT'
         GOTO ID.ERROR
      END
*
      MSG.TYPE = FIELD(COMI,'.',1)
      IF DOT2 THEN
         APP.FORMAT = COMI[DOT1 + 1,DOT2 - DOT1 - 1]
         FORMAT = COMI[DOT2 + 1,99]
      END ELSE
         APP.FORMAT = FIELD(COMI,'.',2)
         FORMAT = 1
      END
*
      IF MSG.TYPE = '' THEN
         E ='DE.DFS.MESSAGE.TYPE.ENT'
         GOTO ID.ERROR
      END
*
* Validation for numeric Message type is removed.
*

*
* Message type must not be more than 4 characters
*
      IF LEN(MSG.TYPE) > 4 THEN
         E ="DE.DFS.MSG.TYPE.LENGTH.INCORRECT"
         GOTO ID.ERROR
      END
*
* Format code must not be more than 4 characters
*
      IF LEN(FORMAT) > 4 THEN
         E ="DE.DFS.FORMAT.CODE.LENGTH.INCORRECT"
         GOTO ID.ERROR
      END
*
* Format code must be numeric
*
      IF NOT(NUM(FORMAT)) THEN
         E ="DE.DFS.FORMAT.CODE.NUMERIC"
         GOTO ID.ERROR
      END
*
* Application format must not be more than 4 characters
*
      IF LEN(APP.FORMAT) > 4 THEN
         E ="DE.DFS.APP.FORMAT.CODE.LENGTH.INCORRECT"
         GOTO ID.ERROR
      END
*
* Application format must be numeric
*
      IF NOT(NUM(APP.FORMAT)) THEN
         E ="DE.DFS.APP.FORMAT.CODE.NUMERIC"
         GOTO ID.ERROR
      END
*
* Application format must be 1, if entered
*
* Now allows multiple application formats for SWIFT
*
      IF APP.FORMAT THEN
      END ELSE APP.FORMAT = '1'
*
* Format must be 1, if entered
*
      IF FORMAT THEN
         IF FORMAT <> '1' THEN
            E ='DE.DFS.FORMAT.CODE.1'
            GOTO ID.ERROR
         END
      END ELSE FORMAT = '1'
*
* Message type must exist on the message file
*
      ENRIX=''
      CHECKFILE2 = "DE.MESSAGE":FM:DE.MSG.DESCRIPTION:FM:"L.A"
      CALL DBR(CHECKFILE2,MSG.TYPE,ENRIX)
      IF ETEXT <> '' THEN
         E=ETEXT
         GOTO ID.ERROR
      END
*
* Get message record from message file
*
      MATREAD R.MSG FROM F.DE.MESSAGE,MSG.TYPE ELSE MAT R.MSG = ''
*
      ID.ENRI = ENRIX
      V$KEY = MSG.TYPE:'.':APP.FORMAT:'.':FORMAT
      ID.NEW = V$KEY
      COMI = V$KEY
      CALL RECORD.READ
      IF MESSAGE = "REPEAT" THEN GOTO ID.INPUT
      CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
      BEGIN CASE
            CASE SCREEN.MODE = "MULTI" ; IF FILE.TYPE = "I" THEN CALL FIELD.MULTI.INPUT ; ELSE CALL FIELD.MULTI.DISPLAY
         CASE FILE.TYPE = "I" ; CALL FIELD.INPUT
         CASE OTHERWISE ; CALL FIELD.DISPLAY
      END CASE
*------------------------------------------------------------------------
HANDLE.MESSAGE:
      BEGIN CASE
         CASE MESSAGE = "REPEAT" ; NULL
         CASE MESSAGE = "VAL"
            MESSAGE = ""
            IF V$FUNCTION = "D" OR V$FUNCTION = "R" THEN
*========================================================================
REM "HANDLING REVERSAL:
*========================================================================
               NULL
            END ELSE
*========================================================================
REM "HANDLING 'VAL'-CHECKS:
*
* For all fields associated with a field id, only one field can have a
* conversion of CUS, CUSTOMER, SIGN,x,y or TAG. Field id must be 3
* characters long
*
               SAVED.FIELD.ID = ''
               SAVED.FIELD.POS = ''
               MAX.VALUES = COUNT(R.NEW(DE.SWT.FIELD.NAME),VM) + 1
               R.NEW(DE.SWT.HEADER.POS) = ''
               FOR AV = 1 TO MAX.VALUES
                  IF R.NEW(DE.SWT.FIELD.ID)<1,AV> THEN
                     SAVED.FIELD.ID = R.NEW(DE.SWT.FIELD.ID)<1,AV>
                     SAVED.FIELD.POS = AV
                     CONV.FIELD = 0
                  END
                  SMC = COUNT(R.NEW(DE.SWT.CONVERSION)<1,AV>,SM)+(R.NEW(DE.SWT.CONVERSION)<1,AV> NE "")
                  FOR AS = 1 TO SMC
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,AS> MATCHES "CUSTOMER":VM:"CUS":VM:"TAG":VM:"AMT,":VM:"AMOUNT,":VM:"CSW" THEN
                        IF CONV.FIELD THEN
                           ETEXT ='DE.DFS.CONVERSION.USED.FLD.TAG'
                           AF = DE.SWT.CONVERSION
                           CALL STORE.END.ERROR
                        END
                        CONV.FIELD = 1
*
* Field id must be 3 characters
*
                        IF LEN(SAVED.FIELD.ID) <> 3 THEN
                           ETEXT ='DE.DFS.CONVERSION.INVALID.FLD.TAG'
                           AF = DE.SWT.CONVERSION
                           CALL STORE.END.ERROR
                        END
                     END
*
**
**
**
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,AS>[1,1] = "@" THEN        ; * Subroutine
*
                        SROUTINE.NAME= R.NEW(DE.SWT.CONVERSION)<1,AV,AS>[2,99]
                        COMPILED.OR.NOT = ''
                        RETURN.INFO = ''
                        CALL CHECK.ROUTINE.EXIST(SROUTINE.NAME,COMPILED.OR.NOT,RETURN.INFO)
                        IF NOT(COMPILED.OR.NOT) THEN
*
                           ETEXT ="DE.DFS.ROUTINE.NOT.CATALOGED"
                           CALL STORE.END.ERROR
                        END
                     END
*
*
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,AS>[1,6] = 'AGENT*' THEN
                        FIRST.MSG.FLD = FIELD(R.NEW(DE.SWT.CONVERSION)<1,AV,AS>,'*',2)
                        SECOND.MSG.FLD = FIELD(R.NEW(DE.SWT.CONVERSION)<1,AV,AS>,'*',3)
                        IF FIRST.MSG.FLD = '' OR SECOND.MSG.FLD = '' THEN
                           ETEXT ='DE.DFS.INVALID.FORMAT.CONVERSION'
                           CALL STORE.END.ERROR
                        END
*
                        LOC.FIELD.NAME = FIRST.MSG.FLD
                        GOSUB LOCATE.FIELD.NAME
                        IF NOT(LOC.POS) THEN
                           ETEXT = 'DE.DFS.NOT.FOUND.ON.DE.MESSAGE':FM:FIRST.MSG.FLD
                           CALL STORE.END.ERROR
                        END
*
                        LOC.FIELD.NAME = SECOND.MSG.FLD
                        GOSUB LOCATE.FIELD.NAME
                        IF NOT(LOC.POS) THEN
                           ETEXT = 'DE.DFS.NOT.FOUND.ON.DE.MESSAGE':FM:SECOND.MSG.FLD
                           CALL STORE.END.ERROR
                        END
*
                     END
**
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,AS> EQ "" THEN
                        AF = DE.SWT.CONVERSION
                        IF AS GT 1 THEN
                           ETEXT ="DE.DFS.NULL.LINES.NOT.ALLOWED"
                           CALL STORE.END.ERROR
                        END ELSE         ; * 1st line is blank
                           IF SMC GT 1 THEN
                              ETEXT ="DE.DFS.NULL.LINES.NOT.ALLOWED"
                              CALL STORE.END.ERROR
                           END
                        END
                     END
*
                  NEXT AS
*
* Check that field name exists on the message file
*
                  AS = ""
*
                  LOC.FIELD.NAME = R.NEW(DE.SWT.FIELD.NAME)<1,AV>
                  GOSUB LOCATE.FIELD.NAME
                  IF NOT(LOC.POS) THEN
                     IF R.NEW(DE.SWT.FIELD.NAME)<1,AV>[1,6] <> 'TOTAL.' THEN
                        AF = DE.SWT.FIELD.NAME
                        ETEXT ='DE.DFS.DOES.NOT.EXIST.ON.MESSAGE.TABLE'
                        CALL STORE.END.ERROR
                     END
                  END
*
*
* If calculation is entered, check that the field is numeric on the
* message file
*
                  IF R.NEW(DE.SWT.CALCULATION)<1,AV> THEN
*
                     LOC.FIELD.NAME = R.NEW(DE.SWT.FIELD.NAME)<1,AV>
                     GOSUB LOCATE.FIELD.NAME
                     IF LOC.POS THEN
                        IF R.MSG(LOC.MSG.PRINT.TYPE)<1,LOC.POS> <> 'N' THEN
                           AF = DE.SWT.CALCULATION
                           ETEXT = 'DE.DFS.FLD.NUMERIC'
                           CALL STORE.END.ERROR
                        END
                     END
*
                  END
*
* If field name is TOTAL.n, only conversions allowed are AMT,
* AMOUNT, AMT,x,y, AMOUNT,x,y and SIGN,x,Y
*
                  IF R.NEW(DE.SWT.FIELD.NAME)<1,AV>[1,6] = 'TOTAL.' THEN
                     ALLOWED.FOR.TOTAL = 0
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,1>[1,3] = 'AMT' THEN ALLOWED.FOR.TOTAL = 1
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,1>[1,6] = 'AMOUNT' THEN ALLOWED.FOR.TOTAL = 1
                     IF R.NEW(DE.SWT.CONVERSION)<1,AV,1>[1,4] = 'SIGN' THEN ALLOWED.FOR.TOTAL = 1
                     IF ALLOWED.FOR.TOTAL = 0 THEN
                        ETEXT ='DE.DFS.CONVERSION.NOT.ALLOWED.TOTAL.N'
                        AF = DE.SWT.CONVERSION ; AS = 1
                        CALL STORE.END.ERROR
                     END
                  END
*
* If multiple is blank, default to 'NO'
*
                  AS = ""
                  BEGIN CASE
                     CASE R.NEW(DE.SWT.MULTIPLES)<1,AV> MATCHES '':VM:"N"
                        R.NEW(DE.SWT.MULTIPLES)<1,AV> = 'NO'
*
                     CASE R.NEW(DE.SWT.MULTIPLES)<1,AV> = "Y"          ; * Okay
*
                     CASE R.NEW(DE.SWT.MULTIPLES)<1,AV> = "NO"         ; * Okay
*
                     CASE 1              ; * Must be a field name
*
                        LOC.FIELD.NAME = R.NEW(DE.SWT.MULTIPLES)<1,AV>
                        GOSUB LOCATE.FIELD.NAME
                        IF LOC.POS THEN
*
                           LOCATE R.NEW(DE.SWT.MULTIPLES)<1,AV> IN R.NEW(DE.SWT.FIELD.NAME)<1,AV> SETTING YPOS THEN
                           END ELSE
                              ETEXT ="DE.DFS.DEFINED.AFTER.CURRENT.FLD"
                              AF = DE.SWT.MULTIPLES
                              CALL STORE.END.ERROR
                           END
                        END ELSE
                           ETEXT ="DE.DFS.DOES.NOT.EXIST.ON.MESSAGE.TABLE"
                           AF = DE.SWT.MULTIPLES
                           CALL STORE.END.ERROR
                        END
*
                  END CASE
*
* If inward or outward routine are blank, default to 'NO'
*
                  IF R.NEW(DE.SWT.INWARD.ROUTINE)<1,AV> = '' THEN R.NEW(DE.SWT.INWARD.ROUTINE)<1,AV> = 'NO'
                  IF R.NEW(DE.SWT.OUTWARD.ROUTINE)<1,AV> = '' THEN R.NEW(DE.SWT.OUTWARD.ROUTINE)<1,AV> = 'NO'
                  IF R.NEW(DE.SWT.HEADER.NAME)<1,AV> THEN
*
* Check that duplicate header names have not been entered
*
                     LOCATE R.NEW(DE.SWT.HEADER.NAME)<1,AV> IN R.NEW(DE.SWT.HEADER.NAME)<1,1> SETTING POS ELSE POS = 0
                     IF AV > POS THEN
                        ETEXT ='DE.DFS.DUP'
                        AF = DE.SWT.HEADER.NAME
                        CALL STORE.END.ERROR
                     END
                  END
*
* Output header position
*
                  BEGIN CASE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = ''
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = ''
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'MESSAGE.TYPE'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.MESSAGE.TYPE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'APP.FORMAT'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.APP.FORMAT
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'DISPOSITION'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.DISPOSITION
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'PRIORITY'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.PRIORITY
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'STATUS'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.STATUS
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'DESTINATION'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.DESTIN.CODE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'APP.PDE'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.APP.PDE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'ACCOUNT'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.AC.NO.
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'CUSTOMER'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.CUSTOMER.NO
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'COMPANY'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.COMPANY.CODE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'OVR.DEL.ADD'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.OVR.DEL.ADD
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'OVR.CARRIER'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.CAR.OVR
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'LANGUAGE'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.LANGUAGE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'VALUE.DATE'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.VALUE.DATE
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'CURRENCY'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.CURRENCY
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'AMOUNT'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.AMOUNT
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'DEPARTMENT'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.DEPARTMENT
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'TRANS.REF'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.TRANS.REF
                     CASE R.NEW(DE.SWT.HEADER.NAME)<1,AV> = 'APP.QUEUE'
                        R.NEW(DE.SWT.HEADER.POS)<1,AV> = DE.HDR.APP.QUEUE
                  END CASE
*
               NEXT AV
*
* Validations for user block and user field.

               AF = DE.SWT.USER.BLOCK
               AV = ""
*               IF R.NEW(DE.SWT.MESSAGE.TYPE) EQ '103' THEN
                  NO.USER.BLCKS = COUNT(R.NEW(DE.SWT.USER.FIELD),VM) + 1
                  NUB = 1
                  LOOP
                  UNTIL NUB > NO.USER.BLCKS
                     USR.BLCK = R.NEW(DE.SWT.USER.BLOCK)<1,NUB>
                     USR.FLD = R.NEW(DE.SWT.USER.FIELD)<1,NUB>
                     BEGIN CASE
                        CASE USR.BLCK AND USR.FLD
* check in DE.MESSAGE
                           LOC.FIELD.NAME = USR.FLD
                           GOSUB LOCATE.FIELD.NAME
                           IF NOT(LOC.POS) THEN
                              AF = DE.SWT.USER.FIELD
                              AV = NUB
                              ETEXT ='DE.DFS.DOES.NOT.EXIST.ON.MESSAGE.TABLE'
                              CALL STORE.END.ERROR
                           END
                        CASE USR.BLCK
                           AF = DE.SWT.USER.FIELD
                           AV = NUB
                           ETEXT ="EB.RTN.NULL.LINES.NOT.ALLOWED"
                           CALL STORE.END.ERROR
                        CASE USR.FLD
                           AF = DE.SWT.USER.BLOCK
                           AV = NUB
                           ETEXT ="EB.RTN.NULL.LINES.NOT.ALLOWED"
                           CALL STORE.END.ERROR

                     END CASE
                     NUB+=1
                  REPEAT
                  AF = DE.SWT.USER.BLOCK
                  CALL FT.NULLS.CHK
                  AF = DE.SWT.USER.FIELD
                  CALL FT.NULLS.CHK
                  AF = DE.SWT.USER.BLOCK
                  CALL DUP
                  AF = DE.SWT.USER.FIELD
                  CALL DUP
*
*========================================================================
REM "HANDLE AUTOM. CALCULATED FIELDS (BEGINNING WITH OVERRIDE):
*========================================================================
REM "HANDLING UPDATE SPECIAL FILES:
*========================================================================
            END
            CALL UNAUTH.RECORD.WRITE
            IF MESSAGE = "ERROR" THEN GOTO FIELD.DISPLAY.OR.INPUT
            IF MESSAGE = "AUT" THEN GOTO HANDLE.MESSAGE
         CASE MESSAGE = "AUT"
*========================================================================
REM "DEFINE FINAL CHECKS BEFORE STORING AUTHORISED LIFE FILE RECORD:
*========================================================================
*      IF R.NEW(V-8)[1,1] = "R" THEN
*        E = "REVERSAL NOT ALLOWED"; GOTO ID.ERROR
* reversal normally only after special checks
* e.g. you can't reverse CUSTOMER record before ACCOUNT record
*      END
            CALL AUTH.RECORD.WRITE
            IF MESSAGE = "ERROR" THEN GOTO FIELD.DISPLAY.OR.INPUT
         CASE OTHERWISE
*========================================================================
REM "DEFINE SPECIAL FIELD CHECKS:
*========================================================================
*
            BEGIN CASE
*
* If field id is entered, it must exist on the translation file
*
               CASE AF = DE.SWT.FIELD.ID
                  IF COMI THEN
                     FIELD.ID = COMI
                     FLID = ''
                     CHECKFILE2 = "DE.TRANSLATION":FM:DE.TRA.DESCRIPTION:FM:"L"
                     CALL DBR(CHECKFILE2,'SW':FIELD.ID,FLID)
                     IF ETEXT <> "" THEN
                        E ="DE.DFS.INVALID.FLD.TAG"
                        T.SEQU = "IFLD" ; CALL ERR
                        GOTO FIELD.DISPLAY.OR.INPUT
                     END
                     COMI.ENRI = FLID
                  END ELSE
*
* Field id must be entered for first value
*
                     IF AV = 1 THEN
                        E ='DE.DFS.FIRST.ENTRY.CANT.NULL'
                        T.SEQU = 'IFLD' ; CALL ERR
                        GOTO FIELD.DISPLAY.OR.INPUT
                     END
                  END
*
* Field name must exist on the message file, unless field name is TOTAL.n
*
               CASE AF = DE.SWT.FIELD.NAME
                  IF COMI[1,6] = 'TOTAL.' THEN
                     TOTAL.NO = COMI[7,99]
                     IF NOT(NUM(TOTAL.NO)) THEN
                        E ='DE.DFS.INVALID.KEYWORD'
                        GOTO FIELD.ERROR
                     END
                     IF TOTAL.NO < 1 OR TOTAL.NO > 9 THEN
                        E ='DE.DFS.INVALID.KEYWORD'
                        GOTO FIELD.ERROR
                     END
                  END ELSE
*
                     LOC.FIELD.NAME = COMI
                     GOSUB LOCATE.FIELD.NAME
                     IF NOT(LOC.POS) THEN
                        E ="DE.DFS.DOES.NOT.EXIST.ON.MESSAGE.TABLE"
                        T.SEQU = "IFLD" ; CALL ERR
                        GOTO FIELD.DISPLAY.OR.INPUT
                     END
*
                  END
*
* Validate conversion
*
               CASE AF = DE.SWT.CONVERSION
                  IF COMI THEN
*
* Conversion must be AMT, AMOUNT, DATE, CUS, CUSTOMER, ACC, ACCOUNT, TAG,
* SIGN,x,y, AMOUNT,x,y, AMT,x,y, PAGE.NO, TABLE, TRANS /, CUS*FULL or
* CRLF, CSW
*
* If field name is TOTAL.n, only conversion of AMT, AMOUNT, AMT,x,y,
* AMOUNT,x,y and SIGN,x,y
*
                     ALLOWED.FOR.TOTAL = 0
*
                     LOCATE COMI IN CONV<1> SETTING IND ELSE
*
                        BEGIN CASE
**
                           CASE COMI[1,6] = 'AGENT*'
                              FIRST.MSG.FLD = FIELD(COMI,'*',2)
                              SECOND.MSG.FLD = FIELD(COMI,'*',3)
                              IF FIRST.MSG.FLD = '' OR SECOND.MSG.FLD = '' THEN
                                 E ='DE.DFS.INVALID.FORMAT.CONVERSION'
                                 GOTO FIELD.ERROR
                              END
*
*
                              LOC.FIELD.NAME = FIRST.MSG.FLD
                              GOSUB LOCATE.FIELD.NAME
                              IF NOT(LOC.POS) THEN
                                 E = 'DE.DFS.NOT.FOUND.ON.DE.MESSAGE':FM:FIRST.MSG.FLD
                                 GOTO FIELD.ERROR
                              END
                              LOC.FIELD.NAME = FIRST.MSG.FLD
                              GOSUB LOCATE.FIELD.NAME
                              IF NOT(LOC.POS) THEN
                                 E = 'DE.DFS.NOT.FOUND.ON.DE.MESSAGE':FM:SECOND.MSG.FLD
                                 GOTO FIELD.ERROR
                              END
*
**
                           CASE COMI[1,3] = 'ERI'
                              LOCATE 'AMT' IN R.NEW(AF)<AV,1> SETTING POS ELSE
                                 LOCATE 'AMOUNT' IN R.NEW(AF)<AV,1> SETTING POS ELSE
                                    E ="DE.DFS.SPECFIED.AMT.CONVERSION"
                                    GOTO FIELD.ERROR
                                 END
                              END
*
                           CASE COMI[1,1] = "@"
                              IF NOT(COMI[2,99]) THEN
                                 E ="DE.DFS.NO.ROUTINE.NAME.SUPPLIED"
                                 GOTO FIELD.ERROR
                              END
*
                           CASE COMI[1,5] = 'TABLE'
                              IF COMI[6,1] THEN
                                 IF COMI[6,1] <> ' ' THEN
                                    E ='DE.DFS.INVALID.CONVERSION'
                                    GOTO FIELD.ERROR
                                 END
                              END
*
                           CASE COMI[1,4] = 'AMT,'
                              IF COMI[6,1] <> ',' OR COMI[8,99] THEN
                                 E ='DE.DFS.INVALID.CONVERSION'
                                 GOTO FIELD.ERROR
                              END
                              ALLOWED.FOR.TOTAL = 1
*
                           CASE COMI[1,7] = 'AMOUNT,'
                              IF COMI[9,1] <> ',' OR COMI[11,99] THEN
                                 E ='DE.DFS.INVALID.CONVERSION'
                                 GOTO FIELD.ERROR
                              END
                              ALLOWED.FOR.TOTAL = 1
*
                           CASE COMI[1,5] = 'SIGN,'
                              IF COMI[7,1] <> ',' OR COMI[9,99] THEN
                                 E ='DE.DFS.INVALID.CONVERSION'
                                 GOTO FIELD.ERROR
                              END
                              ALLOWED.FOR.TOTAL = 1
*
*
* Allow CONVERSION of any FMT pattern.
                           CASE COMI[1,4] = 'FMT,'
                              ALPHA.STRING = 'ABCD' ; ALPHA.SCODE = ''
                              NUM.STRING = '1234' ; NUM.SCODE = ''
                              FMT.PATTERN = COMI[5,99] ; FMT.OUTPUT = ''
                              FMT.OUTPUT = FMT(ALPHA.STRING,FMT.PATTERN)
                              ALPHA.SCODE = STATUS()
                              FMT.OUTPUT = FMT(NUM.STRING,FMT.PATTERN)
                              NUM.SCODE = STATUS()

                              IF ALPHA.SCODE # '0' AND NUM.SCODE # '0' THEN
                                 E ='DE.DFS.INVALID.FORMAT'
                                 GOTO FIELD.ERROR
                              END
*
*
                           CASE OTHERWISE
                              X = INDEX(COMI,'*',1)
                              IF X = 0 THEN
                                 E ='DE.DFS.INVALID.CONVERSION'
                                 GOTO FIELD.ERROR
                              END
                        END CASE
                     END
*
                     IF COMI = 'AMT' OR COMI = 'AMOUNT' THEN ALLOWED.FOR.TOTAL = 1
*
                     IF R.NEW(DE.SWT.FIELD.NAME)<1,AV>[1,6] = 'TOTAL.' THEN
                        IF ALLOWED.FOR.TOTAL = 0 THEN
                           E ='DE.DFS.CONVERSION.NOT.ALLOWED.TOTAL.N'
                           GOTO FIELD.ERROR
                        END
                     END
*
                  END ELSE
                     IF AS GT 1 THEN
                        E ="DE.DFS.NULL.FLD.NOT.ALLOWED"
                        GOTO FIELD.ERROR
                     END
                  END
*
* Validate calculation
*
               CASE AF = DE.SWT.CALCULATION
                  IF COMI THEN
                     IF COMI[1,6] = 'TOTAL.' THEN
                        TOTAL.NO = COMI[7,99]
                        IF NOT(NUM(TOTAL.NO)) THEN
                           E ='DE.DFS.INVALID.CALCULATION'
                           GOTO FIELD.ERROR
                        END
                        IF TOTAL.NO < 1 OR TOTAL.NO > 9 THEN
                           E ='DE.DFS.INVALID.CALCUATION'
                           GOTO FIELD.ERROR
                        END
*
* Field from message file must be numeric
*
*
                        LOC.FIELD.NAME = R.NEW(DE.SWT.FIELD.NAME)<1,AV>
                        GOSUB LOCATE.FIELD.NAME
                        IF LOC.POS THEN
                           IF R.MSG(LOC.MSG.PRINT.TYPE)<1,LOC.POS> <> 'N' THEN
                              E ='DE.DFS.FLD.NUMERIC'
                              GOTO FIELD.ERROR
                           END
                        END
*
                     END ELSE
                        E ='DE.DFS.INVALID.CALCULATION'
                        GOTO FIELD.ERROR
                     END
                  END
*
* If multiples is 'Y', then field id must be entered, otherwise default
* to NO
*
               CASE AF = DE.SWT.MULTIPLES
                  BEGIN CASE
                     CASE COMI = ''
                        COMI = 'NO'
                     CASE COMI = 'Y'
                        IF R.NEW(DE.SWT.FIELD.ID)<1,AV> = '' THEN
                           E ='DE.DFS.FLD.TAG.MISS'
                           GOTO FIELD.ERROR
                        END
*
                     CASE NOT(COMI MATCHES "NO":VM:"N")
                        IF R.NEW(DE.SWT.FIELD.ID)<1,AV> = "" THEN
                           E ="DE.DFS.FLD.TAG.MISS"
                           GOTO FIELD.ERROR
                        END ELSE
*
                           LOC.FIELD.NAME = COMI
                           GOSUB LOCATE.FIELD.NAME
                           IF NOT(LOC.POS) THEN
                              E ="DE.DFS.DOES.NOT.EXIST.ON.MESSAGE.TABLE"
                              GOTO FIELD.ERROR
                           END
*
                        END
*
                  END CASE
*
* If inward routine is blank, default to 'NO'
*
               CASE AF = DE.SWT.INWARD.ROUTINE
                  IF COMI = '' THEN COMI = 'NO'
*
* If outward routine is blank, default to 'NO'
*
               CASE AF = DE.SWT.OUTWARD.ROUTINE
                  IF COMI = '' THEN COMI = 'NO'
               CASE AF = DE.SWT.HEADER.NAME
*
* Header name must not already have been entered
*
                  IF COMI THEN
                     LOCATE COMI IN R.NEW(DE.SWT.HEADER.NAME)<1,1> SETTING X ELSE X = 0
                     IF X AND AV > X THEN
                        E ='DE.DFS.DUP'
                        T.SEQU = 'IFLD' ; CALL ERR
                        GOTO FIELD.DISPLAY.OR.INPUT
                     END
                  END
            END CASE
            IF T.SEQU <> '' THEN T.SEQU<-1> = A + 1
            GOTO FIELD.DISPLAY.OR.INPUT
*------------------------------------------------------------------------
      END CASE
      GOTO ID.INPUT
*************************************************************************
*
* Locate field name in user field and else locate in system
* in system fields and get the data from coresponding position.
*----------------------------------------------------------------
LOCATE.FIELD.NAME:
      LOCATE LOC.FIELD.NAME IN R.MSG(DE.MSG.USR.FIELD.NAME) < 1, 1 > SETTING LOC.POS ELSE LOC.POS = 0
      IF LOC.POS THEN
         LOC.MSG.FIELD.NAME = DE.MSG.USR.FIELD.NAME
         LOC.MSG.PRINT.TYPE = DE.MSG.USR.PRINT.TYPE
         LOC.MSG.LENGTH = DE.MSG.USR.LENGTH
         LOC.MSG.SINGLE.MULTI = DE.MSG.USR.SING.MULT
         LOC.MSG.MANDATORY = DE.MSG.USR.MANDATORY

      END ELSE
         LOCATE LOC.FIELD.NAME IN R.MSG(DE.MSG.FIELD.NAME) < 1, 1 > SETTING LOC.POS ELSE LOC.POS = 0
         IF LOC.POS THEN
            LOC.MSG.FIELD.NAME = DE.MSG.FIELD.NAME
            LOC.MSG.PRINT.TYPE = DE.MSG.PRINT.TYPE
            LOC.MSG.LENGTH = DE.MSG.LENGTH
            LOC.MSG.SINGLE.MULTI = DE.MSG.SINGLE.MULTI
            LOC.MSG.MANDATORY = DE.MSG.MANDATORY
         END
      END
      RETURN
*
*-----------------------------------------------------------------------------
FIELD.ERROR:
      T.SEQU = 'IFLD'
      CALL ERR
      GOTO FIELD.DISPLAY.OR.INPUT
   END
