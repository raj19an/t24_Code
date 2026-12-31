* Version 6 21/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>-104</Rating>
    SUBROUTINE DATACAPT.TAPE
*
*************************************************************************
*
* Modifications
*
* 20/09/88 - EB8801067
*            Validate multivalues separately - narrative from ISYS
*            can be > 35 characters and is split over two values. Each
*            value must be validated separately.
*
* 14/09/02 - GLOBUS_EN_10001121
*          Conversion Of all Error Messages to Error Codes
* 17/10/03 - EN_10002033
*            T24 Non Stop Data.Capture, today's date is part of the key to
*            DATA.CAPTURE, DC.BATCH.CONTROL, DC.DEPT.BATCH.CONTROL
*
* 08/03/07 - BG_100013209
*            CODE.REVIEW changes.
*
************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.DATA.CAPTURE
    $INSERT I_F.DC.BATCH.CONTROL
    $INSERT I_F.DATES         ;* EN_10002033
*
    EQU R.BATCH TO LOCAL3
    EQU BATCH.LOCKED TO LOCAL4
    F.TAPE.NAME = "FILE1"
*************************************************************************
*
    E = ""
    JUL.DATE = R.DATES(EB.DAT.JULIAN.DATE)[3,5]
*
* Check availability of tape file
    OPEN "", F.TAPE.NAME TO F.TAPE ELSE
        E = "DC.RTN.MISS.FILE":FM:F.TAPE.NAME     ;* BG_100013209 - S
        RETURN
    END   ;*BG_100013209 - E

*
* Check 'TAP'-use by F-Function:
    IF V$FUNCTION <> "F" THEN
        E ="DC.RTN.INVALID.FUNT.TAPUSE" ; RETURN
    END
*
* Check that batch is locked (resp. that batch no. keyed in before):
    IF NOT(BATCH.LOCKED) THEN
        E ="DC.RTN.BATCH.MISS"          ;* BG_100013209 - S
        RETURN
    END   ;*BG_100013209 - E

*
* Batch must be 990, 991 etc., where the last digit defines the used
* entries when more than 998 (990 for entries 1-998, 991 for
* 999-1996 etc.):

    YFMT.DEPT.BATCH = FMT(BATCH.LOCKED,"7'0'R")

    IF YFMT.DEPT.BATCH[5,2] <> 99 THEN
        E ="DC.RTN.INVALID.BATCH" ; RETURN
    END
    YITEM.FROM = 1 ; YITEM.TO = 998 ; YNO = YFMT.DEPT.BATCH[7,1]
    LOOP WHILE YNO DO
        YITEM.FROM += 998 ; YITEM.TO += 998 ; YNO -= 1
    REPEAT
*
* Check that batch has only the (dummy) starting record:
    IF R.BATCH<DC.BAT.LCY.AMOUNT.DEBIT> OR R.BATCH<DC.BAT.LCY.AMOUNT.CREDIT> OR COUNT(R.BATCH<DC.BAT.ITEMS.USED>,VM) > 1 THEN
        E ="DC.RTN.BATCH.ALREADY.USED" ; RETURN
    END
    IF R.BATCH<DC.BAT.ITEMS.USED> <> 1 THEN
        E ="DC.RTN.DUMMY.STARTING.REC.1.MISS" ; RETURN
    END
*
* SELECT File and (when within range) read record:
    YNO.ENTRIES = 0 ; CLEARSELECT ; SELECT F.TAPE
    LOOP
        READNEXT YID ELSE
            YID = 0 ;* BG_100013209 - S
        END         ;* BG_100013209 - E

    WHILE YID DO

        GOSUB READ.AND.PROCESS          ;* BG_100013209  - S / E
    REPEAT
    IF R.BATCH<DC.BAT.ITEMS.USED> = 1 THEN
        E ="DC.RTN.TAPE.ENTRIES.BATCH.MISS" ; RETURN
    END
*
* Finish work be Unlocking batch control record:
* record and JOURNAL.UPDATE:
    BATCH.LOCKED = "" ; CALL JOURNAL.UPDATE (ID.NEW)
    RETURN          ;* successful end of pgm
*
*************************************************************************
*
* BG_100013209 - S
*==================
READ.AND.PROCESS:
*==================


    IF YID >= YITEM.FROM THEN
        IF YID <= YITEM.TO THEN         ;*BG_100013209 - S / E
            READ YR.TAPE FROM F.TAPE, YID ELSE
                TEXT = "MISSING FILE=":F.TAPE.NAME:" ID=":YID
                GOSUB FATAL.ERROR
            END

            GOSUB STORE.FIELDS          ;* BG_100013209 - S /E
*
* Fields with invalid content (e.g. alpha in a numeric field) will be
* cleared and remarked in override field:
            YOV.NO = 1
            FOR AF = 1 TO DC.DC.DEPARTMENT.CODE

                GOSUB CLEAR.INVALID.FIELDS        ;* BG_100013209 - S / E
            NEXT AF


*
* Calculate local amount (when missing):
*
            GOSUB CALCULATE.LOCAL.AMOUNT          ;* BG_100013209 - S / E
*
* Remark Id in DC.BATCH.RECORD fields (Used and not auth. no.s):
            LOCATE YID IN R.BATCH<DC.BAT.ITEMS.NOT.AUTH,1> BY "AR" SETTING X ELSE
                INS YID BEFORE R.BATCH<DC.BAT.ITEMS.NOT.AUTH,X>
            END
            LOCATE YID IN R.BATCH<DC.BAT.ITEMS.USED,1> BY "AR" SETTING X ELSE
                INS YID BEFORE R.BATCH<DC.BAT.ITEMS.USED,X>
            END
*
* Update internal entry fields and Write to DATA.CAPTURE file, Write
* Batch record to DC.BATCH.CONTROL file and finish by JOURNAL.UPDATE
            R.NEW(V-8) = "FHLD" ; R.NEW(V-6) = TNO:"_":OPERATOR:"_"
* Add '_' to save Name of first operator (F- or T-function)
            X = OCONV(DATE(),"D-")
            X = X[9,2]:X[1,2]:X[4,2]:TIME.STAMP[1,2]:TIME.STAMP[4,2]
            R.NEW(V-5) = X
            CALL F.MATWRITE ("F.DATA.CAPTURE$NAU", ID.NEW, MAT R.NEW, V)
            CALL F.WRITE ("F.DC.BATCH.CONTROL", 'DC':JUL.DATE:BATCH.LOCKED, R.BATCH)      ;* EN_10002033
            CALL JOURNAL.UPDATE (ID.NEW)
*
        END         ;* BG_100013209 - S / E
    END
    RETURN
*
*************************************************************************************************************
*
*=====================
CLEAR.INVALID.FIELDS:
*=====================

    IF AF = DC.DC.OVERRIDE THEN
        AF += 1
    END
    IF R.NEW(AF) THEN
        NO.OF.VALUES = COUNT(R.NEW(AF),VM) + 1
        FOR AV = 1 TO NO.OF.VALUES
            COMI = R.NEW(AF)<1,AV>
            ROUTINE = "IN2":T(AF)<1>
            CALL @ROUTINE (N(AF), T(AF))
            IF ETEXT THEN
                ETEXT = "DC.RTN.ERROR.FIELD":FM:AF:VM:AV:VM:COMI:VM:ETEXT
                R.NEW(DC.DC.OVERRIDE)<1,YOV.NO> = ETEXT ; YOV.NO += 1
                R.NEW(AF)<1,AV> = ""
            END ELSE
                R.NEW(AF)<1,AV> = COMI
            END
        NEXT AV
    END

    RETURN
*
*************************************************************************************************************
*
*========================
CALCULATE.LOCAL.AMOUNT:
*========================


    IF R.NEW(DC.DC.AMOUNT.FCY) THEN
        IF R.NEW(DC.DC.CURRENCY) <> LCCY THEN
            IF NOT(R.NEW(DC.DC.AMOUNT.LCY)) THEN
                CALL MIDDLE.RATE.CONV.CHECK(R.NEW(DC.DC.AMOUNT.FCY),R.NEW(DC.DC.CURRENCY),R.NEW(DC.DC.EXCHANGE.RATE),R.NEW(DC.DC.CURRENCY.MARKET),R.NEW(DC.DC.AMOUNT.LCY), "", "")
            END
        END
    END

    RETURN
*
*************************************************************************************************************
*
*=============
STORE.FIELDS:
*=============


*
* Define ID.NEW and fill R.NEW in accordance to content of tape record:
    LOOP WHILE YID > 998 DO YID -= 998 ; REPEAT
    MAT R.NEW = "" ; ID.NEW = 'DC':JUL.DATE:YFMT.DEPT.BATCH:FMT(YID,"3'0'R")    ;* EN_10002033
    YNO.ENTRIES += 1
    PRINT @(24,2):FMT(ID.NEW,"R####-###-###"):"  ":YNO.ENTRIES:
    R.NEW(DC.DC.ACCOUNT.NUMBER) = YR.TAPE<1>
    R.NEW(DC.DC.SIGN) = YR.TAPE<2>
    R.NEW(DC.DC.AMOUNT.LCY) = YR.TAPE<3>
    R.NEW(DC.DC.TRANSACTION.CODE) = YR.TAPE<4>
    R.NEW(DC.DC.PL.CATEGORY) = YR.TAPE<5>
    R.NEW(DC.DC.CUSTOMER.ID) = YR.TAPE<6>
    R.NEW(DC.DC.PRODUCT.CATEGORY) = YR.TAPE<7>
    R.NEW(DC.DC.VALUE.DATE) = YR.TAPE<8>
    IF NOT(NUM(R.NEW(DC.DC.ACCOUNT.NUMBER))) THEN
        R.NEW(DC.DC.VALUE.DATE) = ""
    END
* Don't store date for internal accounts
    R.NEW(DC.DC.CURRENCY) = YR.TAPE<9>
    IF R.NEW(DC.DC.CURRENCY) = LCCY THEN
        R.NEW(DC.DC.CURRENCY) = ""
* Don't store local currency code
    END
    R.NEW(DC.DC.AMOUNT.FCY) = YR.TAPE<10>
    R.NEW(DC.DC.POSITION.TYPE) = YR.TAPE<11>
    R.NEW(DC.DC.OUR.REFERENCE) = YR.TAPE<12>
    R.NEW(DC.DC.REVERSAL.MARKER) = YR.TAPE<13>
    R.NEW(DC.DC.EXPOSURE.DATE) = YR.TAPE<14>
    R.NEW(DC.DC.CURRENCY.MARKET) = 1    ;* YR.TAPE<15>
    R.NEW(DC.DC.DEPARTMENT.CODE) = YR.TAPE<16>
*
* Store narratives (split when more than 34 char.):
    NARR = TRIMB(YR.TAPE<17>) ;* remove trailing blanks
    IF LEN(NARR) < 35 THEN
        R.NEW(DC.DC.NARRATIVE) = NARR
    END ELSE
        R.NEW(DC.DC.NARRATIVE) = NARR[1,34]
        R.NEW(DC.DC.NARRATIVE)<1,2> = NARR[35,34]
    END

    RETURN
*
*************************************************************************************************************
*
FATAL.ERROR:
    CALL FATAL.ERROR ("DATACAPT.TAPE")
*
*************************************************************************
END
