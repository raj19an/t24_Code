*-----------------------------------------------------------------------------
* <Rating>-123</Rating>
*-----------------------------------------------------------------------------
* Version 6 29/09/00  GLOBUS Release No. 200508 30/06/05

    SUBROUTINE E.PM.GAP

* This routine will build R.RECORD for the PMGAP analysis enquiry
* The layout of the R.RECORD is defined by the
* standard selection record NOFILE.PM.AVG.RATES.

**********************************************************************
* 16/05/96      GB9600737
*                       Make sure the the ID in ID.LIST has the '\MNE'
*                       appended to it so that multi company consolidation
*                       works correctly. Strip it out to read the DPC record
*
* 31/07/01 - GLOBUS_EN_10000052
*            Data consolidation by period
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
*
* 03/12/07 - CI_10052728
*            fix iconv for next period, just strip out spaces
*
******************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_PM.ENQ.COMMON
    $INSERT I_F.CURRENCY
    $INSERT I_F.PM.CALENDAR
    $INSERT I_F.PM.DLY.POSN.CLASS
    $INSERT I_F.PM.ENQ.PARAM

    GOSUB INITIALISE
    GOSUB SELECT.DLY.POSN.CLASS

    IF ID.LIST = '' THEN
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

****************************************************************************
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
        IF V$DATE GT LAST.DATE THEN
            GOSUB INIT.LINE   ;* Initialise New Elemement
        END

        MAT DPC.REC = ''
*
        DPC.ID = FIELD(ID,'*',1)
        MATREAD DPC.REC FROM DPC.FILES(MNEMON),DPC.ID THEN
            GOSUB PROCESS.DPC
        END

SKIP.REC:

    REPEAT

* FINISH OFF

    GOSUB FINISH.OFF

    RETURN

*******************************************************************************************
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
    PRIN.AMT = 0
    PRIN.AMT<2> = 0
    AVG.RATE = ''
    ANNUAL.INT = ''
    ACTUAL.INT = ''
    WEIGHTED.PRIN = ''

*
    IF R$PM.ENQ.PARAM(PM.ENQ.CALENDAR) THEN
        LOOP
            NEXT.DATE.COUNT += 1
            LAST.DATE = R$PM.CALENDAR(PM.C.END.DATE)<1,NEXT.DATE.COUNT>
            IF R$PM.ENQ.PARAM(PM.ENQ.DATE.PERIOD) EQ 'PERIOD' THEN
                NEXT.PERIOD = R$PM.CALENDAR(PM.C.PERIOD)<1,NEXT.DATE.COUNT>
            END ELSE
                NEXT.PERIOD = R$PM.CALENDAR(PM.C.END.DATE)<1,NEXT.DATE.COUNT>
                NEXT.PERIOD = OCONV(ICONV(NEXT.PERIOD,'D') ,'D2E-')
            END
            CONVERT ' ' TO '' IN NEXT.PERIOD
        UNTIL (LAST.DATE GE V$DATE)
        REPEAT
*
    END ELSE
        LAST.DATE = V$DATE
        IF R$PM.ENQ.PARAM(PM.ENQ.CONSOL.PERIOD) NE 'D' THEN
            IF LEN(LAST.DATE) LT 8 THEN
                LAST.DATE = TODAY
            END
            CALL PERIOD.END.DATE(R$PM.ENQ.PARAM(PM.ENQ.CONSOL.PERIOD),LAST.DATE,NEXT.PERIOD)
            LAST.DATE = NEXT.PERIOD
            NEXT.PERIOD = OCONV(ICONV(NEXT.PERIOD,'D'),'D2E-')
        END ELSE
            NEXT.PERIOD = OCONV(ICONV(LAST.DATE,'D') ,'D2E-')
        END
        CONVERT ' ' TO '' IN NEXT.PERIOD
    END
*
    RETURN


*****************************************************************************************
PROCESS.DPC:
************

    DPC.CCY = DPC.ID['.',5,1]
    IF DPC.CCY NE PM$CCY THEN
        CALL E.PM.DPC.CONVERT(DPC.ID, MAT DPC.REC, PM$CCY)
    END

* Sum takings and placings - remember takings (liabs) must be given
* a negative sign.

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
            PRIN.AMT<ASST.LIAB> += AMT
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

****************************************************************************************************
FINISH.OFF:
***********

    IF LINE.COUNT THEN
        GOSUB FIN.LINE
    END

* Final updates to R.RECORD.

    R.RECORD<1> = PM$CCY
    R.RECORD<2> = BASIS

* Remove leading value marks

    FOR X = 3 TO 14
        DEL R.RECORD<X,1,0>
    NEXT
    DEL R.RECORD<30,1,0>

* Finally calculate the average and weighted average interest rates for
* both assets and liabilities.

    FOR AL = 1 TO 2
        IF TOT.PRIN.AMT<AL> THEN
            AVG.INT.RATE<AL> = TOT.ANNUAL.INT<AL> / TOT.PRIN.AMT<AL>
        END ELSE
            AVG.INT.RATE = 0
        END
    NEXT AL

    R.RECORD<20> = AVG.INT.RATE<1>
    R.RECORD<21> = AVG.INT.RATE<2>
    R.RECORD<26> = LAST.DATE  ;* Record the final date


* SET VM.COUNT prior to returning to the enquiry.

    VM.COUNT = DCOUNT(R.RECORD<3>, VM)

    RETURN

***********************************************************************************************
FIN.LINE:
*=========


* Get the actual interest rates and therefore the annual interest amount
* for both the assets and the laibilites. Also calculate the
* remaining interest to be paid.  A weighted principal amount is also
* calculated. These three items are then summed for all dates so that
* the averagfe and weighted avreage rates can be calculated.

    FOR ASST.LIAB = 1 TO 2
        XX = 1
        ANNUAL.INT<ASST.LIAB> = 0
        LOOP
            INT.CODE = INT.STR<ASST.LIAB,XX>
        WHILE INT.CODE
            AMT = AMT.STR<ASST.LIAB,XX>
            GOSUB GET.RATE
            ANNUAL.INT<ASST.LIAB> += AMT * RATE
            XX += 1
        REPEAT

        IF PRIN.AMT<ASST.LIAB> THEN
            AVG.RATE<ASST.LIAB> = ANNUAL.INT<ASST.LIAB> / PRIN.AMT<ASST.LIAB>
        END

        TOT.PRIN.AMT<ASST.LIAB> += PRIN.AMT<ASST.LIAB>
        TOT.ANNUAL.INT<ASST.LIAB> += ANNUAL.INT<ASST.LIAB>
        TOT.ACTUAL.INT<ASST.LIAB> += ACTUAL.INT<ASST.LIAB>
        TOT.WEIGHTED.PRIN<ASST.LIAB> += WEIGHTED.PRIN<ASST.LIAB>

    NEXT ASST.LIAB


* Update totals


    CONVERT SM TO ' ' IN TXN.ARRAY

* Update R.RECORD

    R.RECORD<3> := VM : NEXT.PERIOD
    R.RECORD<5> := VM : PRIN.AMT<1>
    R.RECORD<6> := VM : PRIN.AMT<2>
    R.RECORD<7> := VM : AVG.RATE<1>
    R.RECORD<8> := VM : AVG.RATE<2>
    R.RECORD<13> := VM : ANNUAL.INT<1>
    R.RECORD<14> := VM : ANNUAL.INT<2>
    R.RECORD<30> := VM : TXN.ARRAY

    RETURN


GET.RATE:
*========

    INT.CODE<2> = AMT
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
            BASIS = 360
        END ELSE
            BASIS = 365
        END
    END

    DIM DPC.REC(50)
    DIM DPC.FILES(50)
    INT.STR = ''
    AMT.STR = ''
    NEXT.DATE.COUNT = 0

    TOT.PRIN.AMT = 0
    TOT.PRIN.AMT<2> = 0
    TOT.ANNUAL.INT = 0
    TOT.ACTUAL.INT = 0
    TOT.WEIGHTED.PRIN = 0

    AVG.INT.RATE = ''
    AVG.WEIGHTED.RATE = ''

    RETURN


******
END
