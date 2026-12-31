*-----------------------------------------------------------------------------
* <Rating>-129</Rating>
*-----------------------------------------------------------------------------
* Version 7 29/09/00  GLOBUS Release No. 200508 30/06/05

    SUBROUTINE E.PM.DISCOUNTED.PL

* This routine will build R.RECORD for the PM discounted P&L enquiries.
* The layout of R.RECORD is defined in the standard selection record
* NOFILE.PM.DPAL.

**********************************************************************
* 16/05/96 GB9600737
*   Make sure the the ID in ID.LIST has the '\MNE'
*   appended to it so that multi company consolidation
*   works correctly. Strip it out to read the DPC record
*
*
* 28/09/98 - GB9801153
*            Allow NCU to be reported under EUR
*
* 22/08/04 - CI_10022433
*            The size of the dimensioned arrays DPC.REC,DPC.FILES
*            be increated to 50 ,to avoid the array index out of found
*            while running pm related enquiries.  This happens only when
*            the field COM.CONSOL.FROM in COMPANY.CONSOL having more than 10 mv's.
*
* 19/01/05 - CI_10026445
*            Removed the writing of R.RECORD into VOC to improve performance.
*
* 24/01/07 - CI_10046838
*            cater for multi valued banded interest rates related to amount
*
*****************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_PM.ENQ.COMMON
    $INSERT I_F.CURRENCY
    $INSERT I_F.PM.DLY.POSN.CLASS
    $INSERT I_F.PM.ENQ.PARAM

    GOSUB INITIALISE

* Call E.PM.AC.RATES to get a list of all BASIC.INTEREST keys which
* will be held in a labelled common so that repetetive selects are
* not required.

    CALL E.PM.AC.RATES("SETUP", "", "", "", "")

    GOSUB SELECT.DLY.POSN.CLASS

    IF ID.LIST = '' THEN
        TEXT = 'NO RECORDS SELECTED'
        IF (RUNNING.UNDER.BATCH) THEN
            PRINT TEXT : ' PM.DPAL'
        END ELSE
            CALL REM
        END
        RETURN
    END

    GOSUB CONSOLIDATE.DPC.DATA

    RETURN



**************************************************************************
*                       INTERNAL ROUTINES
**************************************************************************

SELECT.DLY.POSN.CLASS:
*=====================

* Call E.PM.SEL.POSN.CLASS to get a list of PM.DLY.POSN.CLASS IDs and
* associated file mnemonics required. This routine requires an ID to the
* PM.ENQ.PARAM file which defines the records required for the enquiry.
* In addition information regarding the signing conventions required for
* the enquiry are returned. The PM.ENQ.PARAM will have already been
* loaded in the labelled common area (I_PM.ENQ.PARAM) by the routine
*  E.PM.INT.COMMON.

    ENQ.PARAM.ID = O.DATA
    ID.LIST = ''
    MNEMON.LIST = ""

    CALL E.PM.SEL.POSN.CLASS(ID.LIST, MNEMON.LIST, MAT DPC.FILES)

    RETURN


CONSOLIDATE.DPC.DATA:
*====================

* Loop through all the position class records selected and consolidate
* them by date, asset or liability and insterest code.

    LAST.DATE = ""
    LINE.COUNT = 0

    LOOP
        REMOVE ID FROM ID.LIST SETTING POINT1
        REMOVE MNEMON FROM MNEMON.LIST SETTING POINT2
    WHILE ID

        V$DATE = FIELD(ID,'.',6)
        IF V$DATE NE LAST.DATE THEN
            GOSUB INIT.LINE   ;* Initialise New Elemement
        END

        MAT DPC.REC = ''
*
* GB9600737
*
        DPC.ID = FIELD(ID,'*',1)
        MATREAD DPC.REC FROM DPC.FILES(MNEMON),DPC.ID THEN
*
            GOSUB PROCESS.DPC.REC
        END

        LAST.DATE = V$DATE

    REPEAT

* FINISH OFF
    GOSUB FINISH.OFF

    RETURN

*************************************************************************
PROCESS.DPC.REC:
****************

    WCCY = DPC.ID['.',5,1]
    IF WCCY NE PM$CCY THEN
        CALL E.PM.DPC.CONVERT(DPC.ID, MAT DPC.REC, PM$CCY)
    END
*
* GB9600737
*

* Sum takings and placings - remember takings (liabs) must be given
* a negative sign.

    TAKINGS -= DPC.REC(PM.DPC.AMOUNT)<1,2,1>
    PLACINGS += DPC.REC(PM.DPC.AMOUNT)<1,1,1>

    TXN.ARRAY := ID:SM

* Loop through all interest codes and amounts and consolidate the asset
* and liability amounts by interest code in the arrays INT.STR and
* INT.STR.

    FOR ASST.LIAB = 1 TO 2
        XX = 10
        LOOP
            INT.CODE = DPC.REC(PM.DPC.AMT.CODE)<1,ASST.LIAB,XX>
        WHILE INT.CODE
            AMT = DPC.REC(PM.DPC.AMOUNT)<1,ASST.LIAB,XX>
            IF ASST.LIAB = 2 THEN
                AMT = AMT * -1          ;* Liabs are -ve
            END
            IF INT.CODE[1,1] EQ 'F' THEN
                INT.CODE = INT.CODE:'*':DPC.REC(PM.DPC.AVG.RATE)<1,ASST.LIAB,XX>
            END
            LOCATE INT.CODE IN INT.STR<ASST.LIAB, 1> SETTING I.POS THEN
                AMT.STR<ASST.LIAB, I.POS> += AMT
            END ELSE
                INS INT.CODE BEFORE INT.STR<ASST.LIAB, I.POS>
                INS AMT BEFORE AMT.STR<ASST.LIAB, I.POS>
            END
            XX += 1
        REPEAT
    NEXT ASST.LIAB

    RETURN

********************************************************************
FINISH.OFF:
***********

    IF LINE.COUNT THEN
        GOSUB FIN.LINE
    END

* Final updates to R.RECORD.

    R.RECORD<1> = PM$CCY
    R.RECORD<2> = DAYS.BASIS

* Remove leading value marks

    FOR X = 3 TO 16
        DEL R.RECORD<X,1,0>
    NEXT
    DEL R.RECORD<30,1,0>

* Add totals to R.RECORD

    R.RECORD<20> = TOT.PLACINGS
    R.RECORD<21> = TOT.TAKINGS
    R.RECORD<22> = TOT.PLACINGS.INT
    R.RECORD<23> = TOT.TAKINGS.INT
    R.RECORD<24> = TOT.CLOSE.OUT.PL
    R.RECORD<25> = TOT.PV.PAL
    R.RECORD<26> = LAST.DATE  ;* Record the final date


    RETURN


**************************************************************************
INIT.LINE:
*=========

* Initialisation for each date.

    IF LINE.COUNT THEN
        GOSUB FIN.LINE
    END

    LINE.COUNT += 1
    AMT.STR = ''
    INT.STR = ''
    TXN.ARRAY = ''
    TAKINGS = 0
    PLACINGS = 0
    AMT.X.RATE = ''

    RETURN


FIN.LINE:
*=========

* Get the actual interest rates and therefore the interest amounts for
* each of the consolidated amount and interest codes.

    FOR ASST.LIAB = 1 TO 2
        XX = 1
        AMT.X.RATE<ASST.LIAB> = 0
        LOOP
            INT.CODE = INT.STR<ASST.LIAB,XX>
        WHILE INT.CODE
            AMT = AMT.STR<ASST.LIAB,XX>
            GOSUB GET.RATE
            AMT.X.RATE<ASST.LIAB> += AMT * RATE
            XX += 1
        REPEAT
    NEXT

* Calculate the number of days from today to maturity - use LAST.DATE as
* by this stage DATE has been cycled forward.

    DAYS = (ICONV(LAST.DATE,'D') - ICONV(TODAY,'D'))
    IF DAYS < 0 THEN
        DAYS = 0
    END

    IF PLACINGS THEN
        PLAC.AVG.RATE = AMT.X.RATE<1> / PLACINGS
    END ELSE
        PLAC.AVG.RATE = 0
    END
    IF TAKINGS THEN
        TAK.AVG.RATE = AMT.X.RATE<2> / TAKINGS
    END ELSE
        TAK.AVG.RATE = 0
    END

* Get the market rates from period interest for 01 yeild curve.

    RETURN.CODE = ''
    MKT.PLAC.RATE = ''
    CALL TERMRATE('','01','',PM$CCY,'','O','',LAST.DATE,'YES',MKT.PLAC.RATE,'','','','',RETURN.CODE)
    IF RETURN.CODE THEN
        CRT @(1,20):ETEXT
        RETURN.CODE = ''
    END

    MKT.TAK.RATE = ''
    CALL TERMRATE('','01','',PM$CCY,'','B','',LAST.DATE,'YES',MKT.TAK.RATE,'','','','',RETURN.CODE)
    IF RETURN.CODE THEN
        CRT @(1,20):ETEXT
    END

    MKT.PLAC.RATE = ABS(MKT.PLAC.RATE)
    MKT.TAK.RATE = ABS(MKT.TAK.RATE)
    MKT.MID.RATE = (MKT.PLAC.RATE + MKT.TAK.RATE) / 2

* Calcaute the difference between the interest on the principal amounts
* using the actual deal rates and the prevailing market rates on the
* future maturity dates. This is effectively the cost of closing out
* each of the future daily positions.

    PLACINGS.INT = PLACINGS * (PLAC.AVG.RATE - MKT.MID.RATE) * DAYS
    PLACINGS.INT = PLACINGS.INT / (DAYS.BASIS *100)
    TAKINGS.INT = TAKINGS * (TAK.AVG.RATE - MKT.MID.RATE) * DAYS
    TAKINGS.INT = TAKINGS.INT / (DAYS.BASIS *100)

    CLOSE.OUT.PL = PLACINGS.INT + TAKINGS.INT

* Finally discount the csot of closing the position on eaqch future day
* back to the present value using yeild curve 01.

    FACTOR = 1 / (1 + ((MKT.MID.RATE * DAYS) / (DAYS.BASIS * 100)))
    IF ETEXT THEN
        FACTOR = 0
        ETEXT = ''
    END
    PV.PAL = CLOSE.OUT.PL * FACTOR

* Update totals

    TOT.PLACINGS += PLACINGS
    TOT.TAKINGS += TAKINGS
    TOT.PLACINGS.INT += PLACINGS.INT
    TOT.TAKINGS.INT += TAKINGS.INT
    TOT.CLOSE.OUT.PL += CLOSE.OUT.PL
    TOT.PV.PAL += PV.PAL

    CONVERT SM TO ' ' IN TXN.ARRAY

    R.RECORD<3> := VM : LAST.DATE
    R.RECORD<4> := VM : DAYS
    R.RECORD<5> := VM : PLACINGS
    R.RECORD<6> := VM : TAKINGS
    R.RECORD<7> := VM : PLACINGS.INT
    R.RECORD<8> := VM : TAKINGS.INT
    R.RECORD<9> := VM : CLOSE.OUT.PL
    R.RECORD<10> := VM : PLAC.AVG.RATE
    R.RECORD<11> := VM : TAK.AVG.RATE
    R.RECORD<12> := VM : MKT.PLAC.RATE
    R.RECORD<13> := VM : MKT.TAK.RATE
    R.RECORD<14> := VM : MKT.MID.RATE
    R.RECORD<15> := VM : FACTOR
    R.RECORD<16> := VM : PV.PAL
    R.RECORD<30> := VM : TXN.ARRAY

    RETURN


GET.RATE:
*========

    INT.CODE<2> = ABS(AMT)
    CALL E.PM.AC.RATES(INT.CODE, PM$CCY, BASIS, ASST.LIAB, RATE)
    INT.CODE = INT.CODE<1>
    RETURN


INITIALISE:
*==========

* Initialise all variables and open files.

    F.CURRENCY = ''
    CALL OPF('F.CURRENCY',F.CURRENCY)

    READV CUR.BASIS FROM F.CURRENCY,PM$CCY<1,1>,EB.CUR.INTEREST.DAY.BASIS THEN
        CUR.BASIS = CUR.BASIS[1,1]
        IF CUR.BASIS EQ 'A' OR CUR.BASIS EQ 'B' THEN
            DAYS.BASIS = 360
        END ELSE
            DAYS.BASIS = 365
        END
    END

    DIM DPC.REC(50)
    DIM DPC.FILES(50)
    INT.STR = ''
    AMT.STR = ''

    TOT.PLACINGS = 0
    TOT.TAKINGS = 0
    TOT.PLACINGS.INT = 0
    TOT.TAKINGS.INT = 0
    TOT.CLOSE.OUT.PL = 0
    TOT.PV.PAL = 0

    RETURN


******
END
