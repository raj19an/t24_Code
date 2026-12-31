*-----------------------------------------------------------------------------
* <Rating>787</Rating>
*-----------------------------------------------------------------------------
* Version 19 21/06/01  GLOBUS Release No. G12.0.00 29/06/01
* Version 9.1.0A released on 29/09/89
    SUBROUTINE INFO.ACCT.CR
REM "INFO.ACCT.CR",850415-001,"MAINPGM"
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_SCREEN.VARIABLES
    $INSERT I_F.ACCOUNT
    $INSERT I_F.CATEGORY
    $INSERT I_CustomerService_NameAddress
    $INSERT I_F.TAX
    $INSERT I_F.TRANSACTION
    $INSERT I_F.ACCOUNT.ACCRUAL
    $INSERT I_F.COMPANY
    $INSERT I_F.HOLIDAY
    $INSERT I_F.CURRENCY
* GB0100791 S
    $INSERT I_F.INFO.ACCT.CR
    $INSERT I_F.TAX.TYPE.CONDITION
    $INSERT I_F.CUSTOMER.CHARGE
* GB0100791 E
*
* 28/05/92 - GB9200471
*            FOR LAST.DAY.INCLUSIVE = NO deduct 1 calender
*            day from the cap date, not +1W -2W as before
*
* GB9400210- 09-05-94
*            Allow equivalent currencies, initially for ZAR/ZAL processing
*
* 23/03/01 - GB0100791
*            To fix bugs in PIF. GB0100059
*
* 03/04/01 - GB0100940
*            New fields for Minimum Debit Interest
*
* 18/06/01 - GB0101830
*
* 18/09/02 - GLOBUS_EN_10001159
*          Conversion Of all Error Messages to Error Codes
* 20/09/05 - GLOBUS_CI_33654
*           Make changes to ID to make them browser compatible
*
*
* 20/01/06 - CI_10038335
*            Fatal Error in INFO.ACCT.CR. READ of ACCOUNT.ACCRUAL file
*            changed to call EB.READ.PARAMETER so that the lead/master company
*            records are shared.
*
* 25/02/07 - BG_100013093
*            Renamed AA.PRODUCT.ID to ARRANGEMENT.ID
*
* 06/06/08 - EN_10003706
*            Multiple linked taxes to calculate and apply tax on a tax.
*
* 24/06/08 - EN_10003749
*            Interest accrual adjustment for current cap period. Manual
*            adjustment field added. Move field definitions to a seperate
*            routine
* 04/10/10 - Task - 84420
*            Replace the enterprise(customer service api)code into  Banking framework related 
*            routines which reads CUSTOMER.
*************************************************************************
REM "DEFINE PGM NAME (BY USING 'C/INFO.ACCT.CR/.../G9999')
*========================================================================
    MAT F = "" ; MAT N = "" ; MAT T = "" ; ID.T = ""
    MAT CHECKFILE = "" ; MAT CONCATFILE = ""
    ID.CHECKFILE = "" ; ID.CONCATFILE = ""
*========================================================================
REM "DEFINE PARAMETERS - SEE 'I_RULES'-DESCRIPTION:
    ID.F = "ACCOUNT.NUMBER" ; ID.N = "30.2.C" ; ID.T = "ANY"
***!      ID.CHECKFILE = "ACCOUNT":FM:AC.CUSTOMER:FM:FM:"CUSTOMER":FM:EB.CUS.SHORT.NAME

    CALL STMT.ACCT.CR.FIELDS
*
    PREFIX = "IC.INFCR"
*========================================================================
    IF LEN(V$FUNCTION) > 1 THEN
        RETURN
    END
* RETURN when pgm used to get parameters only
*------------------------------------------------------------------------
    CALL MATRIX.UPDATE
    YR.ACCT.ACCR = ""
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
*
* Test for FUNCTION = '' removed. CI8701487
*
*========================================================================
        IF V$FUNCTION = "E" OR V$FUNCTION = "L" THEN
            CALL FUNCTION.DISPLAY ; V$FUNCTION = ""
        END
        GOTO ID.INPUT
ID.ERROR:
        CALL ERR ; GOTO ID.INPUT
    END
*========================================================================
REM "CHECK ID OR CHANGE STANDARD ID:
*
* Check that the account exists in this company
*

    CAPITAL.DATE = FIELD(ID.NEW,'-',2)
    ID.NEW = FIELD (ID.NEW,'-', 1)

    COMI = ID.NEW
    CALL IN2ACC( '16..C','ACC')
    ID.NEW = COMI


    CALL F.READ("F.ACCOUNT",ID.NEW,R.ACCOUNT,F.ACCOUNT,ER)
    IF ER THEN
        E ="IC.RTN.AC.NOT.COMP"
    END ELSE
        IF R.ACCOUNT<AC.ARRANGEMENT.ID> THEN
            E = "AC.AC.NO.INPUT.AA"
        END ELSE
* SHORT.NAME of customer assaigned to ID.ENRI for enrichment        
            customerKey = R.ACCOUNT<AC.CUSTOMER>
            custNameAddress = ''
            prefLang = LNGG            
            CALL CustomerService.getNameAddress(customerKey, prefLang, custNameAddress)
            ID.ENRI = custNameAddress<NameAddress.shortName>
            
            YCCY = R.ACCOUNT<AC.CURRENCY>
        END
    END
    IF E THEN
        GOTO ID.ERROR
    END
*
* Use V-Function to create the Info-record
*
    IF V$FUNCTION = "V" THEN
        GOSUB VERIFY.ACCOUNT
        IF E THEN
            GOTO ID.ERROR
        END
        GOTO ID.INPUT
    END
*
    T(5)<2,2> = YCCY ; T(7)<2,2> = YCCY ; T(13)<2,2> = YCCY
    T(20)<2,2> = YCCY ; T(21)<2,2> = YCCY ; T(22)<2,2> = YCCY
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
* GB0100791 S
    AF = IC.INFCR.CR.INT.TAX.CODE
    ACCOUNT.NO = ID.NEW
    FN.CUSTOMER.CHARGE = 'F.CUSTOMER.CHARGE' ; F.CUSTOMER.CHARGE = ''
    FN.TAX.TYPE.CONDITION = 'F.TAX.TYPE.CONDITION' ; F.TAX.TYPE.CONDITION = ''
*
    CUSTOMER.NO = R.ACCOUNT<AC.CUSTOMER>
*
    IF NOT(ETEXT) THEN
        R.CUSTOMER.CHARGE = ''
        CALL F.READ(FN.CUSTOMER.CHARGE,CUSTOMER.NO,R.CUSTOMER.CHARGE,F.CUSTOMER.CHARGE,ERRMSG)
        IF NOT(ERRMSG) THEN
            TAX.TYPE.ID = FIELD (R.NEW(AF),'*',2)
            TT.POSN = ''
            LOCATE TAX.TYPE.ID IN R.CUSTOMER.CHARGE<EB.CCH.TAX.TYPE,1> SETTING TT.POSN THEN
                TAX.DEF.GROUP = R.CUSTOMER.CHARGE<EB.CCH.TAX.DEF.GROUP,TT.POSN>
                ERRMSG = ''
                R.TAX.TYPE.CONDITION = ''
                CALL F.READ(FN.TAX.TYPE.CONDITION,TAX.TYPE.ID,R.TAX.TYPE.CONDITION,F.TAX.TYPE.CONDITION,ERRMSG)
                IF NOT(ERRMSG) THEN
                    TG.POSN = ''
                    LOCATE TAX.DEF.GROUP IN R.TAX.TYPE.CONDITION<TAX.TTC.CUST.TAX.GRP,1> SETTING TG.POSN THEN
                        CONTRACT.GRP = '' ; CG.POSN = ''
                        LOCATE CONTRACT.GRP IN R.TAX.TYPE.CONDITION <TAX.TTC.CONTRACT.GRP,TG.POSN,1> SETTING CG.POSN THEN
                            TAX.CODE = R.TAX.TYPE.CONDITION<TAX.TTC.TAX.CODE,TG.POSN,CG.POSN>
                            R.NEW(AF) = TAX.CODE
                        END
                    END
                END
            END
        END
    END
* GB0100791 E
FIELD.DISPLAY.OR.INPUT:
    IF SCREEN.MODE = "MULTI" THEN
        CALL FIELD.MULTI.DISPLAY
    END ELSE
        CALL FIELD.DISPLAY
    END
*------------------------------------------------------------------------
    GOTO ID.INPUT
***************************************************************************************
VERIFY.ACCOUNT:
***************

    COMI = CAPITAL.DATE
    CALL IN2D(10,'D')
    CAPITAL.DATE = COMI
    YID.ACCT = ID.NEW

    ETEXT = '' ; YLAST.CAP.DATE = ''
    YLAST.CAP.DATE = R.ACCOUNT<AC.CAP.DATE.CR.INT>
    YLAST.CAP.DATE = YLAST.CAP.DATE<1,1>
    IF COMI <= YLAST.CAP.DATE THEN
        E ='IC.RTN.DATE.OUTSIDE.CURRENT.PERIOD'
        RETURN
    END
    DELETE F.FILE, YID.ACCT
*************************************************************************
****  Check last day inclusive ?, on 'F.ACCOUNT.ACCRUAL'             ****
*************************************************************************
    IF YR.ACCT.ACCR = "" THEN
        YF.ACCT.ACCR = ""
        READ.ERR = ""
        CALL EB.READ.PARAMETER("F.ACCOUNT.ACCRUAL",'N','',YR.ACCT.ACCR,ID.COMPANY,YF.ACCT.ACCR,READ.ERR)
        IF READ.ERR THEN
            E = "IC.RTN.MISS.FILE.F.ACCOUNT.ACCRUAL,ID":FM:ID.COMPANY
            GOSUB FATAL.ERROR
        END
    END
    YDATE = COMI
    IF YR.ACCT.ACCR<AC.ACR.LAST.DAY.INCLUSIVE> = "NO" THEN
        IF YR.ACCT.ACCR<AC.ACR.EXCLUSIVE.TYPE> = 2 THEN
            F.HOLIDAY = ""
            CALL OPF("F.HOLIDAY",F.HOLIDAY)
            YHOLIDAY.KEY = R.COMPANY(EB.COM.LOCAL.COUNTRY)
            IF YHOLIDAY.KEY = "" THEN
                YHOLIDAY.KEY = R.COMPANY(EB.COM.LOCAL.REGION)
            END ELSE
                YHOLIDAY.KEY := "00"
            END
            YHOLIDAY.KEY = YHOLIDAY.KEY:YDATE[1,4]
            READ YHOLIDAY.REC FROM F.HOLIDAY, YHOLIDAY.KEY ELSE
                YHOLIDAY.REC = ""
            END
            IF YHOLIDAY.REC = "" THEN
                ETEXT ="IC.RTN.HOLIDAY.REC.MISS":FM:YHOLIDAY.KEY
                RETURN
            END
            YMONTH = YDATE[5,2] ; YDAY = YDATE[7,2]
            YM.LOC = EB.HOL.WEEKEND.DAYS + YMONTH
            YWORK.LOC = YHOLIDAY.REC<YM.LOC>[YDAY,1]
            IF YWORK.LOC = "W" THEN
                CALL CDT("",YDATE,"-01C")
            END ELSE
                CALL CDT("",YDATE,"-01W")
                CALL CDT("",YDATE,"-01C")
            END
        END ELSE
            CALL CDT("",YDATE,"-1C")
        END
    END
*
*** Multi-Market
*
* Call FIND.CCY.MKT with call type 1 to initialise for INTEREST and
* CHARGES.
*
    APP.ID = 'AC' ; CALL.TYPE = 1 ; RETURN.CODE = '' ; ERROR.MESSAGE = ''
    MVMT.TYPE = '' ; CCY.MKT = '' ; DEFAULT.MKT = ''
*
    CALL FIND.CCY.MKT(APP.ID,CALL.TYPE,MVMT.TYPE,CCY.MKT,DEFAULT.MKT,RETURN.CODE,ERROR.MESSAGE)
    IF RETURN.CODE THEN
        E = ERROR.MESSAGE
        RETURN
    END
*
    CALL INT.CHARGE.ENTER(YID.ACCT,YDATE,"NYNNNI")
    CALL JOURNAL.UPDATE(YID.ACCT)
    RETURN
*************************************************************************
****  Fatal error handling routine                                   ****
*************************************************************************
FATAL.ERROR:
    TEXT = E ; CALL FATAL.ERROR("INFO.ACCT.CR")
****
END

