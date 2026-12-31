*-----------------------------------------------------------------------------
* <Rating>-92</Rating>
*-----------------------------------------------------------------------------
* Version 7 29/09/00  GLOBUS Release No. 200508 30/06/05

    SUBROUTINE E.PM.WHAT.IF.PL

* This routine will build R.RECORD to be used by the what if P&L enquiry.
* Interest is calculated on each balance on the system based on the 01
* yeild curve and also on a second yeild curve input by the user.

**********************************************************************
* 16/05/96      GB9600737
*                       Make sure the the ID in ID.LIST has the '\MNE'
*                       appended to it so that multi company consolidation
*                       works correctly. Strip it out to read the DPC record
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
******************************************************************************

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_PM.ENQ.COMMON
    $INSERT I_F.CURRENCY
    $INSERT I_F.PM.DLY.POSN.CLASS
    $INSERT I_F.PM.ENQ.PARAM

    GOSUB INITIALISE

    GOSUB SELECT.DLY.POSN.CLASS

    IF ID.LIST = '' THEN
        TEXT = 'NO RECORDS SELECTED'
        IF RUNNING.UNDER.BATCH THEN
            PRINT TEXT : " PM.WIPAL "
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
            DPC.CCY = DPC.ID['.',5,1]
            IF DPC.CCY NE PM$CCY THEN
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
        END

        LAST.DATE = V$DATE

    REPEAT

* FINISH OFF

    IF LINE.COUNT THEN
        GOSUB FIN.LINE
    END

    R.RECORD<1> = PM$CCY
    R.RECORD<2> = PM$YEILD

* Remove leading value marks

    FOR X = 3 TO 16
        DEL R.RECORD<X,1,0>
    NEXT

* Add totals to R.RECORD

    R.RECORD<20> = TOT.PLACINGS
    R.RECORD<21> = TOT.TAKINGS
    R.RECORD<24> = TOT.WHAT.IF.PAL
    R.RECORD<25> = TOT.PV.PAL
    R.RECORD<26> = LAST.DATE  ;* note the final date


    RETURN


INIT.LINE:
*=========

* Initialisation for each element / line

    IF LINE.COUNT THEN
        GOSUB FIN.LINE
    END

    LINE.COUNT += 1
    AMT.STR = ''
    INT.STR = ''
    TXN.ARRAY = ''
    TAKINGS = 0
    PLACINGS = 0
    TOT.WHAT.IF.PL = 0
    TOT.PLACINGS = 0
    TOT.TAKINGS = 0
    TOT.PV.PAL = 0
    AMT.X.RATE = ''

    RETURN

FIN.LINE:
*========

* Use LAST.DATE as by this stage date has been cycled forward to the next
* date.

    DAYS = (ICONV(LAST.DATE,'D') - ICONV(TODAY,'D'))
    IF DAYS < 0 THEN
        DAYS = 0
    END


* Get the mid rate for the valuation yield curve - ie periodic interest 01

    YEILD.CURVE = "01"
    VAL.PLAC.RATE = 0 ; VAL.TAK.RATE = 0 ; VAL.RATE = 0
    GOSUB GET.YEILD.CURVE.RATE

    VAL.PLAC.RATE = PLAC.RATE
    VAL.TAK.RATE = TAK.RATE
    VAL.MID.RATE = MID.RATE

* Now get the mid rate for the what if rate input by the user.

    YEILD.CURVE = PM$YEILD
    WHAT.IF.PLAC.RATE = 0 ; WHAT.IF.TAK.RATE = 0 ; WHAT.IF.RATE = 0
    GOSUB GET.YEILD.CURVE.RATE

    WHAT.IF.PLAC.RATE = PLAC.RATE
    WHAT.IF.TAK.RATE = TAK.RATE
    WHAT.IF.MID.RATE = MID.RATE

    NET.MOVEMENT = PLACINGS + TAKINGS
    RATE.DIFF = VAL.MID.RATE - WHAT.IF.MID.RATE
    WHAT.IF.PAL = (NET.MOVEMENT * RATE.DIFF) / (DAYS.BASIS * 100)
    WHAT.IF.PAL = WHAT.IF.PAL * DAYS

    FACTOR = 1 / (1 + ((VAL.MID.RATE * DAYS) / (DAYS.BASIS * 100)))
    IF ETEXT THEN
        FACTOR = 0
        ETEXT = ''
    END

    PV.PAL = WHAT.IF.PAL * FACTOR

* Update totals

    TOT.PLACINGS += PLACINGS
    TOT.TAKINGS += TAKINGS
    TOT.WHAT.IF.PAL += WHAT.IF.PAL
    TOT.PV.PAL += PV.PAL

    CONVERT SM TO ' ' IN TXN.ARRAY

    R.RECORD<3> := VM : LAST.DATE
    R.RECORD<4> := VM : DAYS
    R.RECORD<5> := VM : PLACINGS
    R.RECORD<6> := VM : TAKINGS
    R.RECORD<7> := VM : NET.MOVEMENT
    R.RECORD<8> := VM : WHAT.IF.PAL
    R.RECORD<9> := VM : VAL.PLAC.RATE
    R.RECORD<10> := VM : VAL.TAK.RATE
    R.RECORD<11> := VM : VAL.MID.RATE
    R.RECORD<12> := VM : WHAT.IF.PLAC.RATE
    R.RECORD<13> := VM : WHAT.IF.TAK.RATE
    R.RECORD<14> := VM : WHAT.IF.MID.RATE
    R.RECORD<15> := VM : FACTOR
    R.RECORD<16> := VM : PV.PAL
    R.RECORD<30> := VM : TXN.ARRAY


    RETURN


GET.YEILD.CURVE.RATE:
*====================

    RETURN.CODE = ''
    PLAC.RATE = ''
    CALL TERMRATE('',YEILD.CURVE,'',PM$CCY,'','O','',LAST.DATE,'YES',PLAC.RATE,'','','','',RETURN.CODE)
    IF RETURN.CODE THEN
        CRT @(1,20):ETEXT
        RETURN.CODE = ''
    END

    TAK.RATE = ''
    CALL TERMRATE('',YEILD.CURVE,'',PM$CCY,'','B','',LAST.DATE,'YES',TAK.RATE,'','','','',RETURN.CODE)
    IF RETURN.CODE THEN
        CRT @(1,20):ETEXT
    END

    PLAC.RATE = ABS(PLAC.RATE)
    TAK.RATE = ABS(TAK.RATE)
    MID.RATE = (PLAC.RATE + TAK.RATE) / 2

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
    AMT.STR = ''

    TOT.PLACINGS = 0
    TOT.WHAT.IF.PAL = 0
    TOT.TAKINGS = 0
    TOT.NET.INTEREST = 0
    TOT.PV.PAL = 0


    RETURN


******
END
