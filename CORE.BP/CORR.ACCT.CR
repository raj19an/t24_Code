* Version 16 21/06/01  GLOBUS Release No. G12.0.00 29/06/01
*-----------------------------------------------------------------------------
* <Rating>917</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE CORR.ACCT.CR
REM "CORR.ACCT.CR",850725-001,"MAINPGM"
*
* GB9400210- 09-05-94
*            Allow equivalent currencies, initially for ZAR/ZAL processing
*
* 16/05/00 - GB0000727
*            cater for ica keys in acct*acct-date, acct*-date format
*
* 23-11-00 - GB0002986 - PJG
*            Add new fields as part of the enhancements for German
*            Withholding Tax.
*
* 04/04/01 - GB0100940
*            New fields for Minimum Debit Interest
*
* 18/06/01 - GB0101830
*
* 18/09/02 - GLOBUS_EN_10001159
*          Conversion Of all Error Messages to Error Codes
*
* 06/06/08 - EN_10003706
*            Multiple linked taxes to calculate and apply tax on a tax.
* 24/06/08 - EN_10003730 & EN_10003749
*            Interest accrual adjustment for current cap period. Manual
*            adjustment field added. Move field definitions to a seperate
*            routine.
* 04/10/10 - Task - 84420
*            Replace the enterprise(customer service api)code into  Banking framework related 
*            routines which reads CUSTOMER.
*************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CATEGORY
    $INSERT I_CustomerService_NameAddress
    $INSERT I_F.TAX
    $INSERT I_F.TRANSACTION
    $INSERT I_F.CURRENCY

*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/CORR.ACCT.CR/.../G9999')
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
    ID.F = "ACCOUNT.NO.DATE" ; ID.N = "55.2" ; ID.T = "A"   ;* GB0000727 cater for ICA keys
    ID.T<4> = "R########################################### # DDDD DD  DD.###" ; ID.T<2> = "ND" ; ID.T<7> = 2
* checkfile "ACCOUNT":FM:AC.CUSTOMER:FM:FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME separately

    CALL STMT.ACCT.CR.FIELDS

*
    PREFIX = "IC.CORCR"
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        ID.R = "aa) Input 2-16 numeric char. (incl. checkdigit) "
        ID.R = ID.R:"ACCOUNT.NUMBER or":FM
        ID.R = ID.R:"ab) Input 3-10 MNEMONIC char. (will "
        ID.R = ID.R:"be converted to ACCOUNT.NUMBER) and":FM
        ID.R = ID.R:"b) '/' and":FM
        ID.R = ID.R:"c) 1-9 date char. and":FM
        ID.R = ID.R:"d) current number (00)1...999":FM
        ID.R = ID.R:"No input b,c) = today's date":FM
        ID.R = ID.R:"No input b,c,d) = current number 1":FM
        ID.R = ID.R:"ACCOUNT.NUMBER must be an ID of ACCOUNT-record "
        ID.R = ID.R:"and relate to an ID of a CUSTOMER-record"
        RETURN
        * RETURN when pgm used to get parameters only
    END
*------------------------------------------------------------------------
    CALL MATRIX.UPDATE
*------------------------------------------------------------------------
ID.INPUT:
    CALL RECORDID.INPUT
    IF MESSAGE = "RET" THEN
        RETURN
    END
* return to PGM.SELECTION
    IF MESSAGE = "NEW FUNCTION" THEN
        *========================================================================
        REM "CHECK FUNCTION:
        IF V$FUNCTION = "V" THEN
            E = "IC.RTN.NO.FUNT.APP.1" ; V$FUNCTION = ""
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
*
*
* GB0000727  re format key for ICA style
*
    SAVE.ID.NEW = ""
    IF FIELD(COMI,"*",2) THEN
        SAVE.ID.NEW = COMI
        *
        * format can be acc*acc-date or acc*-date
        * need to take out * for 1st case, take out acc* for second case
        *
        BEF.DATE = FIELD(COMI,"-",1)
        AFT.DATE = FIELD(COMI,"-",2)
        FIRST.ACC = FIELD(BEF.DATE,"*",1)
        SECOND.ACC = FIELD(BEF.DATE,"*",2)
        IF SECOND.ACC THEN
            COMI = SECOND.ACC:"-":AFT.DATE
        END ELSE
            COMI = FIRST.ACC:"-":AFT.DATE
        END
    END
* GB0000727 e
    CONVERT "." TO "" IN COMI
* cancel '.' (part of mask only)
    COMI2 = FIELD(COMI,"-",ID.T<7>,99) ; COMI = FIELD(COMI,"-",ID.T<7>-1)
    CALL IN2ACC(16.2,"ACC")
    IF ETEXT <> "" THEN
        E = ETEXT ; GOTO ID.ERROR
    END
    YACCOUNT = COMI ; ID.NEW = COMI:"-" ; COMI = COMI2
    IF COMI = "" THEN
        YDATE = TODAY ; YNO = 1
    END ELSE
        X = LEN(COMI)
        IF X < 4 THEN
            YNO = COMI ; YDATE = TODAY
        END ELSE
            YNO = COMI[X-2,3] ; COMI = COMI[1,X-3]
            CALL IN2D(11,"D")
            IF ETEXT <> "" THEN
                E = ETEXT ; GOTO ID.ERROR
            END
            YDATE = COMI
        END
        COMI = YNO ; CALL IN2(3.1,"")
        IF ETEXT <> "" THEN
            E = "IC.RTN.VERSION":FM:ETEXT ; GOTO ID.ERROR ; GOTO ID.ERROR
        END
    END
    V$DISPLAY = TRIMF(FMT(ID.NEW,"R################ # "):YDATE[7,2]:" ":FIELD(T.REMTEXT(19)," ",YDATE[5,2]):" ":YDATE[1,4]:"-":FMT(YNO,'3"0"R'))
    ID.NEW = ID.NEW:YDATE:FMT(YNO,'3"0"R')
    CUSTOMER.NO = ''
    CHECKFILE2 = "ACCOUNT":FM:AC.CUSTOMER
    CALL DBR(CHECKFILE2,YACCOUNT,CUSTOMER.NO)
* get the SHORT.NAME of customer related to account    
    customerId = CUSTOMER.NO
    customerName = ''
    prefLang = LNGG   
    CALL CustomerService.getNameAddress(customerId, prefLang, customerName)    
 * assigned customer's short name to ID.ENRI varible to get enrichment to id.    
    ID.ENRI = customerName<NameAddress.shortName>
    
    IF SAVE.ID.NEW THEN
        ID.NEW = SAVE.ID.NEW  ;* GB0000727 put it back
    END
    IF ETEXT <> "" THEN
        E = ETEXT ; GOTO ID.ERROR
    END
    YCCY = ""
    CALL DBR("ACCOUNT":FM:AC.CURRENCY:FM:"..S",YACCOUNT,YCCY)
    IF ETEXT <> "" THEN
        E = ETEXT ; GOTO ID.ERROR
    END
    T(5)<2,2> = YCCY ; T(7)<2,2> = YCCY ; T(13)<2,2> = YCCY
    T(20)<2,2> = YCCY ; T(21)<2,2> = YCCY ; T(22)<2,2> = YCCY ; T(23)<2,2> = YCCY
* update 'AMT'-Type with Currency
*========================================================================
    CALL RECORD.READ
    IF MESSAGE = "REPEAT" THEN
        GOTO ID.INPUT
    END
    CALL MATRIX.ALTER
*========================================================================
REM "SPECIAL CHECKS OR CHANGE FIELDS AFTER READING RECORD(S):
*========================================================================
FIELD.DISPLAY.OR.INPUT:
    IF SCREEN.MODE = "MULTI" THEN
        CALL FIELD.MULTI.DISPLAY
    END ELSE
        CALL FIELD.DISPLAY
    END
*------------------------------------------------------------------------
    GOTO ID.INPUT
*************************************************************************
    END

