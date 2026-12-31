*-----------------------------------------------------------------------------
* <Rating>2304</Rating>
*-----------------------------------------------------------------------------
* Version 13 25/05/01  GLOBUS Release No. 200511 31/10/05
* Version 9.1.0A released on 29/09/89
    SUBROUTINE LIMIT.DAILY.OS

* 12/09/02 - EN_10001097
*            Conversion of error messages to error codes.
*
* 25/08/03 - EN_10001975
*            New field added to hold the PL value for the
*            enchancement - Impact of the replacement value
*            on the Limits
*
* 08/03/11 - Task 164011
*          - Changes the DBR to use customer API calls
*
REM "LIMIT.DAILY.OS",840822-001,"MAINPGM"
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.CURRENCY
    $INSERT I_F.LIMIT.DAILY.OS
    $INSERT I_F.LIMIT.REFERENCE
    $INSERT I_F.LIMIT
    $INSERT I_CustomerService_NameAddress
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C.LIMIT.DAILY.OS.....G9999')
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
* FIELD DEFINITIONS FOR LIMIT.DAILY.OS
*
    ID.F = "CREDIT.LINE.NO" ; ID.N = "44.5" ; ID.T = "S"
    ID.CONCATFILE = 'AL'
    Z = 0
    Z += 1 ; F(Z) = "XX<TXN.REF.COMPANY" ; N(Z) = "3.2" ; T(Z) = "MNE"
    Z += 1 ; F(Z) = 'XX-TXN.REFERENCE' ; N(Z) = '12' ; T(Z) = "AA"
    Z += 1 ; F(Z) = 'XX-TXN.CURRENCY' ; N(Z) = '3.1' ; T(Z) = "CCY"
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:"L"
    Z += 1 ; F(Z) = 'XX-TXN.AMOUNT' ; N(Z) = '19.1' ; T(Z) = "AMT"
    T(Z)<2,2> = LI.DAILY.OS.TXN.CURRENCY:'.X'
    Z += 1 ; F(Z) = 'XX-TXN.FULL.AMT' ; N(Z) = '19.1' ; T(Z) = "AMT"
    T(Z)<2,2> = LI.DAILY.OS.TXN.CURRENCY:'.X'
    Z += 1 ; F(Z) = 'XX-OTHER.CURRENCY' ; N(Z) = '3.1' ; T(Z) = "CCY"
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:"L"
    Z += 1 ; F(Z) = 'XX-OTHER.AMOUNT' ; N(Z) = '19.1' ; T(Z) = "AMT"
    T(Z)<2,2> = LI.DAILY.OS.OTHER.CURRENCY:'.X'
    Z += 1 ; F(Z) = 'XX-OTHER.FULL.AMT' ; N(Z) = '19.1' ; T(Z) = "AMT"          ;*EN_10001975 s/e
    T(Z)<2,2> = LI.DAILY.OS.OTHER.CURRENCY:'.X'
    Z += 1 ; F(Z) = 'XX>REPL.VALUE' ; N(Z) = '19.1' ; T(Z) = "AMT"    ;*EN_10001975 s/e
    Z += 1 ; F(Z) = 'XX<FROM.CURRENCY' ; N(Z) = '3.1' ; T(Z) = "CCY"
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:"L"
    Z += 1 ; F(Z) = 'XX-TO.CURRENCY' ; N(Z) = '3.1' ; T(Z) = "CCY"
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:"L"
    Z += 1 ; F(Z) = 'XX-FROM.AMOUNT' ; N(Z) = '19' ; T(Z) = "AMT"
    T(Z)<2,2> = LI.DAILY.OS.FROM.CURRENCY:'.X'
    Z += 1 ; F(Z) = 'XX>TO.AMOUNT' ; N(Z) = '19' ; T(Z) = "AMT"
    T(Z)<2,2> = LI.DAILY.OS.TO.CURRENCY:'.X'
    Z += 1 ; F(Z) = 'XX<NET.CCY' ; N(Z) = '3' ; T(Z) = "CCY"
    CHECKFILE(Z) = "CURRENCY":FM:EB.CUR.CCY.NAME:FM:"L"
    Z += 1 ; F(Z) = 'XX>NET.AMOUNT' ; N(Z) = '19' ; T(Z) = "AMT"
    T(Z)<2,2> = LI.DAILY.OS.NET.CCY:'.X'
    Z += 1 ; F(Z) = 'CLEAN.RISK.USED' ; N(Z) = '19' ; T(Z) = "AMT"
    Z += 1 ; F(Z) = 'CLEAN.RISK.AVAIL' ; N(Z) = '19' ; T(Z) = "AMT"
    V = Z ;* number of fields
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        ID.R = "a) 1-6 digits Liability no. or 3-10 char. Mnemonic "
        ID.R := "and":FM
        ID.R := "b) '.' and":FM
        ID.R := "c) 3-7 digits Reference no. and":FM
        ID.R := "d) '.' and":FM
        ID.R := "e) -2 digits Serial no. and":FM
        ID.R := "f) '.' and":FM
        ID.R := "g) -6 digits Customer no. or -10 char. Mnemonic and":FM
        ID.R := "h) '.' and":FM
        ID.R := "i) -9 Date char.":FM
        ID.R := "Input d-i = optional, Serial no. default = 1, "
        ID.R := "Date default = Today"
        RETURN
        * RETURN when pgm used to get parameters only
    END
*------------------------------------------------------------------------
    F.LIMIT.REFERENCE = ""
    CALL OPF ("F.LIMIT.REFERENCE", F.LIMIT.REFERENCE)
*------------------------------------------------------------------------
    CALL MATRIX.UPDATE
*------------------------------------------------------------------------
ID.INPUT:
    CALL RECORDID.INPUT
    IF MESSAGE = "RET" THEN RETURN
* return to PGM.SELECTION
    IF MESSAGE = "NEW FUNCTION" THEN
        *========================================================================
        REM "CHECK FUNCTION:
        IF V$FUNCTION = "V" THEN
            E = "LI.RTN.NO.FUNT.APP.1" ; V$FUNCTION = ""
ID.ERROR:
            CALL ERR ; GOTO ID.INPUT
        END
        *========================================================================
        IF V$FUNCTION = "L" THEN CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
        GOTO ID.INPUT
    END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
*
* This file has a multi-component key which is made up of
* LIABILITY.REFERENCE.SERIAL.CUSTOMER (Note the full stops will
* also be included in this type of input.)
* It is not neccesary for the user to input the serial number
* or the customer code.
* If the serial number is not input then this program will default
* to 01.
    YCOMI.LIAB = FIELD(COMI,".",1) ; YCOMI.REF = FIELD(COMI,".",2)
    YCOMI.SER = FIELD(COMI,".",3) ; IF NOT(YCOMI.SER) THEN YCOMI.SER = 1
    YCOMI.SER = FMT(YCOMI.SER,"2'0'R") ; YCOMI.CUST = FIELD(COMI,".",4)
    YCOMI.DATE = FIELD(COMI,".",5)
    IF FIELD(COMI,".",6,99) THEN E = "" ; GOTO ID.ERROR
*
* Perform checks on data input and get enrichments
*
*
* Liability number
    YRETURN = "" ; COMI = YCOMI.LIAB ; CALL IN2CUS (10.1, "CUS")
    IF ETEXT THEN E ="LI.RTN.INVALID.LIABILITY" ; GOTO ID.ERROR
    YCOMI.LIAB = COMI
    customerKey = YCOMI.LIAB
    customerShortname = ''
    prefLan = LNGG
    CALL CustomerService.getNameAddress(customerKey,prefLan,customerShortname)
    ID.ENRI = customerShortname<NameAddress.shortName>
*
* Limit reference
    COMI = YCOMI.REF ; CALL IN2 (7.3, "")
    IF ETEXT THEN E ="LI.RTN.INVALID.REFERENCE" ; GOTO ID.ERROR
    YCOMI.REF = FMT(YCOMI.REF,"7'0'R") ; YKEY = YCOMI.REF ; YREC = ""
    IF YKEY[1,3] THEN YKEY = YKEY[1,3]:"0000"
    CALL F.READ ("F.LIMIT.REFERENCE", YKEY+0, YREC, F.LIMIT.REFERENCE,
    ETEXT)
    YRETURN = YREC<LI.REF.SHORT.NAME,LNGG>
    IF NOT(YRETURN) THEN YRETURN = YREC<LI.REF.SHORT.NAME,1>
    IF NOT(ETEXT) THEN ID.ENRI := ":":YRETURN
*
* Serial number
    COMI = YCOMI.SER ; CALL IN2 ("2.1", "")
    IF ETEXT THEN E ="LI.RTN.INVALID.SERIAL.NO" ; GOTO ID.ERROR
    YCOMI.SER = FMT(COMI,"2'0'R")
*
* Customer number
    IF YCOMI.CUST THEN
        COMI = YCOMI.CUST ; CALL IN2CUS ("10.1", "CUS")
        IF ETEXT THEN E ="LI.RTN.INVALID.CU" ; GOTO ID.ERROR
        YCOMI.CUST = COMI
        customerKey = YCOMI.CUST
        customerShortname = ''
        prefLan = LNGG
        CALL CustomerService.getNameAddress(customerKey,prefLan,customerShortname)
        YRETURN = customerShortname<NameAddress.shortName>
        IF NOT(ETEXT) THEN ID.ENRI := ":":YRETURN
    END
*
* Date
    IF YCOMI.DATE THEN
        COMI = YCOMI.DATE ; CALL IN2D ("11.1", "D")
        IF ETEXT THEN E ="LI.RTN.INVALID.DATE" ; GOTO ID.ERROR
        YCOMI.DATE = COMI
    END ELSE
        YCOMI.DATE = TODAY
    END
*
    ID.NEW = YCOMI.LIAB:".":YCOMI.REF:".":YCOMI.SER:".":YCOMI.CUST:".":YCOMI.DATE
*========================================================================
    CALL RECORD.READ
*
    IF ID.NEW[".",4,1] THEN
        LIMIT.ID = ID.NEW[".",1,4]
    END ELSE
        LIMIT.ID = ID.NEW[".",1,3]
    END
    LIM.CCY = ""
    CALL DBR("LIMIT":FM:LI.LIMIT.CURRENCY, LIMIT.ID, LIM.CCY)
    ETEXT = ""
    IF LIM.CCY THEN
        T(LI.DAILY.OS.CLEAN.RISK.USED) = "AMT":FM:"-":VM:LIM.CCY:VM:"D"
        T(LI.DAILY.OS.CLEAN.RISK.AVAIL) = "AMT":FM:"-":VM:LIM.CCY:VM:"D"
    END
    IF MESSAGE = "REPEAT" THEN GOTO ID.INPUT
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
    IF SCREEN.MODE = "MULTI" THEN CALL FIELD.MULTI.DISPLAY
    ELSE CALL FIELD.DISPLAY
*------------------------------------------------------------------------
    GOTO ID.INPUT
*************************************************************************
    END

