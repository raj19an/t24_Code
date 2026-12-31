* Version 9 15/11/00  GLOBUS Release No. G11.1.01 11/12/00
*-----------------------------------------------------------------------------
* <Rating>1084</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EU.DATA.BUILD
******************************************************************
* Enter Program Description Here
*-----------------------------------------------------------------------------
* Modification History:
*
* 24/09/04 - BG_100007114
*            Adding a facility for CHECK.RECORD to speicify code that is only run
*            first time in during browser stateless sessions
* 21/02/05 - GLOBUS_BG_100008103
*            INITIAL DATA BUILD CHANGES
*
* 28/03/05 - GLOBUS_BG_100008401
*            ID Check included
* 04/05/05 - GLOBUS_CI_10029884
*            HD0505031
* 10/05/05 - GLOBUS_BG_100008730
*            R.DATA.REC changes
* 01/06/05 - GLOBUS_CI_10030657
*            Dates check included
*
* 30/01/08 - BG_100016878
*            Incorrect use of CACHE.READ.Cache.read of customer changed to F.READ.
*
* 01/02/08 - GLOBUS_BG_100016927 cgraf@temenos.com
*            Replace CACHE.READ with F.READ where it is being used incorrectly
*
* 06/03/09 - CI_10061157
*            EUTax: EU.DATA.BUILD table is showing an error
*
* 20/07/10 - 68871: Amend SC routines to use the Customer Service API's
*
*----------------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_GTS.COMMON
    $INSERT I_F.OFS.STATUS.FLAG
    $INSERT I_F.EU.DATA.BUILD
    $INSERT I_F.SECURITY.MASTER
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_CustomerService_NameAddress
*************************************************************************

    GOSUB DEFINE.PARAMETERS

    IF LEN(V$FUNCTION) GT 1 THEN
        GOTO V$EXIT
    END

    CALL MATRIX.UPDATE

    GOSUB INITIALISE          ;* Special Initialising

*************************************************************************

* Main Program Loop

    LOOP

        CALL RECORDID.INPUT

    UNTIL (MESSAGE EQ 'RET')

        V$ERROR = ''

        IF MESSAGE EQ 'NEW FUNCTION' THEN

            GOSUB CHECK.FUNCTION        ;* Special Editing of Function

            IF V$FUNCTION EQ 'E' OR V$FUNCTION EQ 'L' THEN
                CALL FUNCTION.DISPLAY
                V$FUNCTION = ''
            END

        END ELSE

            GOSUB CHECK.ID    ;* Special Editing of ID
            IF V$ERROR THEN GOTO MAIN.REPEAT

            CALL RECORD.READ

            IF MESSAGE EQ 'REPEAT' THEN
                GOTO MAIN.REPEAT
            END

            GOSUB CHECK.RECORD          ;* Special Editing of Record

            CALL MATRIX.ALTER

            IF V$ERROR THEN GOTO MAIN.REPEAT

            LOOP
                GOSUB PROCESS.FIELDS    ;* ) For Input
                GOSUB PROCESS.MESSAGE   ;* ) Applications
            WHILE (MESSAGE EQ 'ERROR') REPEAT

        END

MAIN.REPEAT:
    REPEAT

    V$EXIT:
    RETURN          ;* From main program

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

    WHILE NOT(MESSAGE)

        GOSUB CHECK.FIELDS    ;* Special Field Editing

        IF T.SEQU NE '' THEN T.SEQU<-1> = A + 1

    REPEAT

    RETURN

*************************************************************************

PROCESS.MESSAGE:

* Processing after exiting from field input (PF5)

    IF MESSAGE = 'DEFAULT' THEN
        MESSAGE = 'ERROR'     ;* Force the processing back
        IF V$FUNCTION <> 'D' AND V$FUNCTION <> 'R' THEN
            GOSUB CROSS.VALIDATION
        END
    END

    IF MESSAGE = 'PREVIEW' THEN
        MESSAGE = 'ERROR'     ;* Force the processing back
        IF V$FUNCTION <> 'D' AND V$FUNCTION <> 'R' THEN
            GOSUB CROSS.VALIDATION
            IF NOT(V$ERROR) THEN
REM >               GOSUB DELIVERY.PREVIEW   ; * Activate print preview
            END
        END
    END

    IF MESSAGE EQ 'VAL' THEN
        MESSAGE = ''
        BEGIN CASE
        CASE V$FUNCTION EQ 'D'
            GOSUB CHECK.DELETE          ;* Special Deletion checks
        CASE V$FUNCTION EQ 'R'
            GOSUB CHECK.REVERSAL        ;* Special Reversal checks
        CASE OTHERWISE
            GOSUB CROSS.VALIDATION      ;* Special Cross Validation
            IF NOT(V$ERROR) THEN
                GOSUB OVERRIDES
            END
        END CASE
        IF NOT(V$ERROR) THEN
            GOSUB BEFORE.UNAU.WRITE     ;* Special Processing before write
        END
        IF NOT(V$ERROR) THEN
            CALL UNAUTH.RECORD.WRITE
            IF MESSAGE NE "ERROR" THEN
                GOSUB AFTER.UNAU.WRITE  ;* Special Processing after write
            END
        END

    END
    IF MESSAGE EQ 'AUT' THEN
        GOSUB AUTH.CROSS.VALIDATION     ;* Special Cross Validation
        IF NOT(V$ERROR) THEN
            GOSUB BEFORE.AUTH.WRITE     ;* Special Processing before write
        END

        IF NOT(V$ERROR) THEN

            CALL AUTH.RECORD.WRITE

            IF MESSAGE NE "ERROR" THEN
                GOSUB AFTER.AUTH.WRITE  ;* Special Processing after write
            END
        END

    END

    RETURN

*************************************************************************
*                      Special Tailored Subroutines                     *
*************************************************************************

CHECK.ID:
* Validation and changes of the ID entered.  Set ERROR to 1 if in error.
    V$ERROR = 0
    E = '' ; COMP.ERR = '' ;
    FN.EU.DATA.BUILD = 'F.EU.DATA.BUILD'
    F.EU.DATA.BUILD = ''
    CALL OPF(FN.EU.DATA.BUILD,F.EU.DATA.BUILD)

    CALL F.READ('F.EU.DATA.BUILD',ID.NEW,R.EDB,F.EU.DATA.BUILD,EDB.ERR)
    IF EDB.ERR THEN
        IF ID.OLD EQ '' AND R.NEW(EU.TXN.RECORD.STATUS) EQ '' AND V$FUNCTION EQ 'I' THEN
            IF ID.NEW[1,9] # ID.COMPANY THEN
                CALL IN2COM('','')
                IF COMI[1,9] # ID.COMPANY THEN
                    ETEXT = "INVALID ENTRY FOR THIS COMPANY"
                END ELSE
                    ID.NEW = COMI
                END
                IF ETEXT # '' THEN
                    E = ETEXT
                    ETEXT = ''
                    CALL ERR
                    V$ERROR = 1
                    RETURN
                END
            END
            R.COMP.REC = '' ; COMP.ERR = ''
            COMPANY.ID = ID.NEW[1,9]
            CALL CACHE.READ('F.COMPANY',COMPANY.ID,R.COMP.REC,COMP.ERR)
            IF COMP.ERR THEN
                E = "MISSING COMPANY"
            END
            IF NOT(COMP.ERR) AND COMI MATCHES '2A7N' THEN
                CUR.TIME = OCONV(TIME(),'MTS')
                ID.NEW = ID.NEW:'.':TODAY:'.':CUR.TIME

            END
            IF E THEN
                V$ERROR = 1
                CALL ERR
            END
        END
    END
    RETURN

*************************************************************************

CHECK.RECORD:

    IF R.NEW(EU.TXN.SELECTION.CRITERIA) = "ALL" THEN
        T(EU.TXN.SELECTION.ID)<3> = "NOINPUT"
    END
* Validation and changes of the Record.  Set ERROR to 1 if in error.

*
* A application runnin in browser will enter CHECK.RECORD multiple
* times during a transaction lifecycle. Any validation that must only
* run when the user first opens the contract must be put in the following
* IF statement
*
    IF OFS$STATUS<STAT.FLAG.FIRST.TIME> THEN      ;* BG_100007114

    END

    RETURN

*************************************************************************

CHECK.FIELDS:
REM > CALL XX.CHECK.FIELDS
    BEGIN CASE
    CASE AF = EU.TXN.SELECTION.CRITERIA
        IF COMI EQ "ALL" THEN
            R.NEW(EU.TXN.SELECTION.ID) = ''
            T(EU.TXN.SELECTION.ID)<3> = "NOINPUT"
            N(EU.TXN.SELECTION.ID) = "35..C"
        END ELSE
            N(EU.TXN.SELECTION.ID) = "35.1.C"
            T(EU.TXN.SELECTION.ID)<3> = ""
        END
    CASE AF = EU.TXN.SELECTION.ID
        BEGIN CASE
        CASE R.NEW(EU.TXN.SELECTION.CRITERIA) = "CUSTOMER"
            IF COMI NE '' THEN 
                 customerKey = COMI
                 customerNameAddress = ''
                 prefLang = LNGG
                 CALL CustomerService.getNameAddress(customerKey,prefLang,customerNameAddress)
                 IF ETEXT = '' THEN
                    COMI.ENRI = customerNameAddress<NameAddress.shortName>
                 END ELSE
                    ETEXT = ''
                    COMI.ENRI = 'Name not found'
                    E = "NOT A VALID CUSTOMER" ;* pre-service functionality
                 END
            END
        CASE R.NEW(EU.TXN.SELECTION.CRITERIA) = "PORTFOLIO"
            IF COMI NE '' THEN
                R.SAM = ''    ;* BG_100016927 S
                ERR = ''
                CALL F.READ(FN.SEC.ACC.MASTER,COMI,R.SAM,F.SEC.ACC.MASTER,ERR)
                COMI.ENRI = R.SAM<SC.SAM.ACCOUNT.NAME>      ;* BG_100016927 E
                IF ERR THEN
                    E = "NOT A VALID PORTFOLIO"
                END
            END
        CASE R.NEW(EU.TXN.SELECTION.CRITERIA) = "SECURITY"
            IF COMI NE '' THEN
                R.SM = ''     ;* BG_100016927 S
                ERR = ''
                CALL F.READ(FN.SECURITY.MASTER,COMI,R.SM,F.SECURITY.MASTER,ERR) ;* BG_100016927 E
                COMI.ENRI = R.SM<SC.SCM.SHORT.NAME>
                IF ERR THEN
                    E = "NOT A VALID SECURITY"
                END
            END
        END CASE
    CASE AF = EU.TXN.FROM.DATE
        IF COMI GT TODAY THEN
            E = "CANNOT BE GREATER THAN TODAY"
        END
    CASE AF = EU.TXN.TO.DATE
        IF COMI GT TODAY THEN
            E = "CANNOT BE GREATER THAN TODAY"
        END
        IF R.NEW(EU.TXN.FROM.DATE) AND COMI THEN
            IF COMI LT R.NEW(EU.TXN.FROM.DATE) THEN
                E = "CANNOT BE LESS THAN FROM.DATE"
            END
        END
    END CASE
    IF E THEN
        T.SEQU = "IFLD"
        CALL ERR
    END

    RETURN

*************************************************************************

CROSS.VALIDATION:

*
    V$ERROR = ''
    ETEXT = ''
    TEXT = ''
*
REM > CALL XX.CROSSVAL
*
* If END.ERROR has been set then a cross validation error has occurred
*
    AF = EU.TXN.SELECTION.CRITERIA
    IF R.NEW(AF) = "ALL" THEN
        T(EU.TXN.SELECTION.ID)<3> = "NOINPUT"
    END
    AF = EU.TXN.SELECTION.ID
    BEGIN CASE
    CASE R.NEW(EU.TXN.SELECTION.CRITERIA) = "CUSTOMER"
        IF R.NEW(AF) NE '' THEN
            customerKey = R.NEW(AF)
            customerNameAddress = ''
            prefLang = LNGG
            CALL CustomerService.getNameAddress(customerKey,prefLang,customerNameAddress)
            IF ETEXT = '' THEN
               T.ENRI = customerNameAddress<NameAddress.shortName>
            END ELSE
               ETEXT = 'NOT A VALID CUSTOMER' ;* pre-service functionality
               T.ENRI = 'Name not found'
            END            
        END
    CASE R.NEW(EU.TXN.SELECTION.CRITERIA) = "PORTFOLIO"
        IF R.NEW(AF) NE '' THEN
            R.SAM = ''        ;* BG_100016927 S
            ERR = ''
            CALL F.READ(FN.SEC.ACC.MASTER,R.NEW(AF),R.SAM,F.SEC.ACC.MASTER,ERR)
            T.ENRI = R.SAM<SC.SAM.ACCOUNT.NAME>   ;* BG_100016927 E
            IF ERR THEN
                ETEXT = "NOT A VALID PORTFOLIO"
            END
        END
    CASE R.NEW(EU.TXN.SELECTION.CRITERIA) = "SECURITY"
        IF R.NEW(AF) NE '' THEN
            R.SM = ''         ;* BG_100016927 S
            ERR = ''
            CALL F.READ(FN.SECURITY.MASTER,R.NEW(AF),R.SM,F.SECURITY.MASTER,ERR)          ;* BG_100016927 E
            T.ENRI = R.SM<SC.SCM.SHORT.NAME>
            IF ERR THEN
                ETEXT = "NOT A VALID SECURITY"
            END
        END
    END CASE
    AF = EU.TXN.FROM.DATE
    IF R.NEW(AF) GT TODAY THEN
        ETEXT = "CANNOT BE GREATER THAN TODAY"
    END
    AF = EU.TXN.TO.DATE
    IF R.NEW(AF) GT TODAY THEN
        ETEXT = "CANNOT BE GREATER THAN TODAY"
    END
    IF R.NEW(EU.TXN.FROM.DATE) AND R.NEW(AF) THEN
        IF R.NEW(AF) LT R.NEW(EU.TXN.FROM.DATE) THEN
            ETEXT = "CANNOT BE LESS THAN FROM.DATE"
        END
    END
    IF ETEXT THEN
        CALL STORE.END.ERROR
    END
    IF END.ERROR THEN
        A = 1
        LOOP UNTIL T.ETEXT<A> <> "" DO A = A+1 ; REPEAT
        T.SEQU = "D"
        T.SEQU<-1> = A
        V$ERROR = 1
        MESSAGE = 'ERROR'
    END
    RETURN          ;* Back to field input via UNAUTH.RECORD.WRITE

*************************************************************************

OVERRIDES:
*
*  Overrides should reside here.
*
    V$ERROR = ''
    ETEXT = ''
    TEXT = ''
REM > CALL XX.OVERRIDE
*

*
    IF TEXT = "NO" THEN       ;* Said NO to override
        V$ERROR = 1
        MESSAGE = "ERROR"     ;* Back to field input

    END
    RETURN

*************************************************************************

AUTH.CROSS.VALIDATION:


    RETURN

*************************************************************************

CHECK.DELETE:


    RETURN

*************************************************************************

CHECK.REVERSAL:


    RETURN

*************************************************************************
DELIVERY.PREVIEW:

    RETURN

*************************************************************************

BEFORE.UNAU.WRITE:
*
*  Contract processing code should reside here.
*
REM > CALL XX.         ;* Accounting, Schedule processing etc etc

    IF TEXT = "NO" THEN       ;* Said No to override
        CALL TRANSACTION.ABORT          ;* Cancel current transaction
        V$ERROR = 1
        MESSAGE = "ERROR"     ;* Back to field input
        RETURN
    END

*
* Additional updates should be performed here
*
REM > CALL XX...



    RETURN

*************************************************************************

AFTER.UNAU.WRITE:


    RETURN

*************************************************************************

AFTER.AUTH.WRITE:


    RETURN

*************************************************************************

BEFORE.AUTH.WRITE:
    CRITERIA = R.NEW(EU.TXN.SELECTION.CRITERIA)
    FROM.DATE = '' ; TO.DATE = ''
    FROM.DATE = R.NEW(EU.TXN.FROM.DATE)
    TO.DATE = R.NEW(EU.TXN.TO.DATE)
    IF CRITERIA NE 'ALL' THEN
        TOTAL.SEL.ID = DCOUNT(R.NEW(EU.TXN.SELECTION.ID),@VM)
        SEL.CNT = 0
        LOOP
            ARR = ''
            SEL.CNT+=1
            SEL.ID = R.NEW(EU.TXN.SELECTION.ID)<1,SEL.CNT>
            ARR = CRITERIA:'*':SEL.ID:'*':FROM.DATE:'*':TO.DATE
            IF R.DATA.REC EQ '' THEN
                R.DATA.REC = ARR
            END ELSE
                R.DATA.REC := FM:ARR
            END
        UNTIL SEL.CNT = TOTAL.SEL.ID
        REPEAT
    END ELSE
        SEL.ID = '' ; ARR = ''
        ARR = CRITERIA:'*':SEL.ID:'*':FROM.DATE:'*':TO.DATE
        IF R.DATA.REC EQ '' THEN
            R.DATA.REC = ARR
        END ELSE
            R.DATA.REC := FM:ARR
        END
    END
    BUILD.ID = FIELD(ID.NEW,'.',1)
    CALL F.WRITE('F.SC.EU.DATA.BUILD.WORK',BUILD.ID,R.DATA.REC)
    SERVICE.ID = 'INITIAL.DATA.BUILD'
    SERVICE.ID<2> = 'SC.EU.DATA.BUILD'
    CALL SERVICE.CONTROL(SERVICE.ID,'START','')
*    CALL SC.EU.DATA.BUILD.NOMULTI(CRITERIA,SEL.ID)
    BEGIN CASE
    CASE R.NEW(V-8)[1,3] = "INA"        ;* Record status
REM > CALL XX.AUTHORISATION
    CASE R.NEW(V-8)[1,3] = "RNA"        ;* Record status
REM > CALL XX.REVERSAL

    END CASE

    RETURN

*************************************************************************

CHECK.FUNCTION:

* Validation of function entered.  Set FUNCTION to null if in error.

    IF INDEX('V',V$FUNCTION,1) THEN
        E = 'EB.RTN.FUNT.NOT.ALLOWED.APP'
        CALL ERR
        V$FUNCTION = ''
    END

    RETURN

*************************************************************************

INITIALISE:

    R.SAM = ''
    R.SM = ''
    F.SEC.ACC.MASTER = ''
    F.SECURITY.MASTER = ''
    ERR = ''
    R.DATA.REC = ''
    F.SC.EU.DATA.BUILD.WORK = ''
    CALL OPF('F.SC.EU.DATA.BUILD.WORK',F.SC.EU.DATA.BUILD.WORK)

    FN.SEC.ACC.MASTER = 'F.SEC.ACC.MASTER'        ;* BG_100016927 S
    F.SEC.ACC.MASTER = ''
    CALL OPF(FN.SEC.ACC.MASTER,F.SEC.ACC.MASTER)

    FN.SECURITY.MASTER = 'F.SECURITY.MASTER'
    F.SECURITY.MASTER = ''
    CALL OPF(FN.SECURITY.MASTER,F.SECURITY.MASTER)          ;* BG_100016927 E

    RETURN

*************************************************************************

DEFINE.PARAMETERS:
* SEE 'I_RULES' FOR DESCRIPTIONS *

    CALL EU.DATA.BUILD.FIELD.DEFINITIONS

    RETURN

*************************************************************************

END
