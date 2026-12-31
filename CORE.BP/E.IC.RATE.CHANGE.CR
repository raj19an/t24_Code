* Version 7 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>337</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.IC.RATE.CHANGE.CR(OUT.DATA,AC1.NO,START.DATE,END.DATE)
*
************************************************************************
* Description:                                                         *
* ============                                                         *
*                                                                      *
*                                                                      *
*                                                                      *
************************************************************************
* Modification Log:                                                    *
* =================                                                    *
*                                                                      *
* 04/03/98 - GB9800155                                                 *
*            Initial version                                           *
*                                                                      *
*                                                                      *
* 12/10/98 - GB9801259
*            Return the effective rate when no end date is supplied
*                                                                      *
* 26/10/98 - GB9801323
*            Correct narrative for final band
*            If level type is specified on the debit side only
*            then the rates would be displayed on the credit's side.
*                                                                      *
* 10/11/98 - GB9801359
*            Don't insert values into OUT array where rates do not
*            exist
*
* 12/01/99 - GB9900037
*            Rates not displayed correctly where ACI and GCI both exist
*            (ACI should take precedence)
*
* 30/06/04 - CI_10020990
*            The enquiry ACC.CURRENT.INT produces incorrect results.This is because
*            in E.IC.RATE.CHANGE, wrong format was assigned to ICONV 'DE/ ' instead of 'DE'.
*
* 13/08/04 - CI_10022073
*            Enquiry produces incorrect results when an account has GCI,ACI and ADI.
*
* 01/09/04 - CI_10022759
*            Changes included to show correct data in the enquiry ACC.CURRENT.INT
*
* 18/11/05 - CI_10036580 / REF:HD0515730
*            Bug fix to display enquiry correctly when it has mixed
*            rate combinations.
*
* 13/03/06 - BG_100010575
*            Created from E.IC.RATE.CHANGE to separate credit details
*            from the rest of the output.
*
************************************************************************
*
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
*
    GOSUB INITIALISE
*
    OUT.DATA = ''
    IF ENQ.SELECTION THEN
        CURRENT.RATE = ''     ;* Set if called with 1 date
        LOCATE "START.DATE" IN ENQ.SELECTION<2,1> SETTING POS THEN
            START.DATE = ENQ.SELECTION<4,POS>
        END ELSE
            RETURN
        END
*
        LOCATE "END.DATE" IN ENQ.SELECTION<2,1> SETTING POS THEN
            END.DATE = ENQ.SELECTION<4,POS>
        END ELSE
            END.DATE = ''
        END
        IF END.DATE = '' THEN CURRENT.RATE = 1    ;* Return rates effective on date passed
    END ELSE
*
* This routine can only be called from an enquiry
*
        RETURN
    END
*
    CALL IC.RATE.CHANGE(AC.NO, START.DATE, END.DATE, RET.DATA, "")
    RATE.CHANGE.DATES = FIELD(RET.DATA,'*',2)
    RET.DATA = FIELD(RET.DATA,'*',1)

* BG_100010575 Lines removed

    CR.RC.DATES = RAISE(RATE.CHANGE.DATES<1>)

*--- Populate for credit.
    INT.DATES = CR.RC.DATES
    BAND.AMT.FLD = IC.RC.CREDIT.BAND.UPTO
    BAND.RATE.FLD = IC.RC.CREDIT.BAND.RATE
    GOSUB POPULATE.RET.DATA

* BG_100010575 Lines removed

    NO.OF.DATES = DCOUNT(RET.DATA<1>, VM)
    FOR I = 1 TO NO.OF.DATES
* BG_100010575 Lines removed
        GOSUB UPD.FOR.CR.TYPE
* BG_100010575 S
* Increment line count to keep description, credits and debits in sync.
        CR.CNT = DCOUNT(RET.DATA<IC.RC.CREDIT.BAND.RATE, I>, SM)
        DR.CNT = DCOUNT(RET.DATA<IC.RC.DEBIT.BAND.RATE, I>, SM)
        IF DR.CNT > CR.CNT THEN
            CNT += DR.CNT - CR.CNT
        END
* BG_100010575 E
* BG_100010575 Lines removed
    NEXT I
    OUT.DATA = LOWER(OUT.DATA)
*
    RETURN
*
*
*
************************************************************************
*
INITIALISE:
*==========
*
*
    AC.NO = AC1.NO
    CNT = 0
* BG_100010575 Lines removed
    IC.RC.CREDIT.RATE.TYPE = 2
    IC.RC.CREDIT.BAND.UPTO = 3
    IC.RC.CREDIT.BAND.RATE = 4
* BG_100010575 Lines removed
    IC.RC.DEBIT.BAND.RATE = 7
* BG_100010575 Lines removed

    RETURN
*
************************************************************************
*
UPD.FOR.CR.TYPE:
*===============
*
*
    BEGIN CASE
    CASE RET.DATA<IC.RC.CREDIT.RATE.TYPE,I> = 'F'
        CNT += 1
        OUT.DATA<CNT> = RET.DATA<IC.RC.CREDIT.BAND.RATE, I>:"%"
    CASE RET.DATA<IC.RC.CREDIT.RATE.TYPE,I> = 'B'
        IF RET.DATA<IC.RC.CREDIT.BAND.RATE, I, 1> NE '' THEN
            CNT += 1
            OUT.DATA<CNT> = RET.DATA<IC.RC.CREDIT.BAND.RATE, I, 1>:"%"
        END
        NO.OF.RATES = DCOUNT(RET.DATA<IC.RC.CREDIT.BAND.RATE,I>, SM)

        IF NO.OF.RATES = 1 THEN
            OUT.DATA<CNT> := " over ":FMT(RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, 1>,'L,0')
        END ELSE
            IF RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, 1> NE '' THEN
                OUT.DATA<CNT> := " from 0 up to ":FMT(RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, 1>,'L,0')
            END
            FOR J = 2 TO NO.OF.RATES
                IF RET.DATA<IC.RC.CREDIT.BAND.RATE, I, J> NE '' THEN
                    CNT += 1
                    OUT.DATA<CNT> = RET.DATA<IC.RC.CREDIT.BAND.RATE, I, J>:"%":" over "
                    OUT.DATA<CNT> := FMT(RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, J-1>,'L,0')
                    IF J <> NO.OF.RATES THEN
                        OUT.DATA<CNT> := " up to ":FMT(RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, J>,'L,0')
                    END
                END
            NEXT J
        END
    CASE RET.DATA<IC.RC.CREDIT.RATE.TYPE,I> = 'L'
        NO.OF.RATES = DCOUNT(RET.DATA<IC.RC.CREDIT.BAND.RATE,I>, SM)
        IF NO.OF.RATES GT 1 THEN
            FOR J = 1 TO NO.OF.RATES
                CNT += 1
* EN_100010575 S/E
                IF J NE NO.OF.RATES THEN
                    OUT.DATA<CNT> = RET.DATA<IC.RC.CREDIT.BAND.RATE, I, J>:"%":" up to "
                    OUT.DATA<CNT> := FMT(RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, J>,'L,0')
                END ELSE
                    OUT.DATA<CNT> = RET.DATA<IC.RC.CREDIT.BAND.RATE, I, J>:"%":" above "
                    OUT.DATA<CNT> := FMT(RET.DATA<IC.RC.CREDIT.BAND.UPTO, I, J-1>,'L,0')
                END
            NEXT J
        END ELSE
            CNT +=1
            OUT.DATA<CNT> = RET.DATA<IC.RC.CREDIT.BAND.RATE, I, 1>:"% over 0"   ;* CI_10022759 S/E
        END
    END CASE
*
    RETURN

* BG_100010575 Lines removed

*-----------------
POPULATE.RET.DATA:
*-----------------

    DATE.LIST = RAISE(RET.DATA<1>)  ;  NO.OF.DATE = DCOUNT(RET.DATA<1>,VM)
    PREV.BAND.AMT = ''   ; PREV.BAND.RATE = ''
    PREV.AMT.CNT = ''   ; NO.OF.BANDS = ''   ;  BDATE = ''
*--- Loop for each rate change date.
    LOOP
        REMOVE BAND.DATE FROM DATE.LIST SETTING BD
    WHILE BAND.DATE:BD
        BDATE += 1
        IF RET.DATA<BAND.RATE.FLD,BDATE> OR RET.DATA<BAND.RATE.FLD,BDATE> THEN
            RATE.LIST = RET.DATA<BAND.RATE.FLD,BDATE>
*--- Check whether whether the date is Group / Account rate change date.
            LOCATE BAND.DATE IN INT.DATES<1,1> SETTING POS THEN
                NO.OF.BANDS = DCOUNT(RATE.LIST,SM)
                PREV.BAND.AMT = RAISE(RET.DATA<BAND.AMT.FLD,BDATE>)
                PREV.BAND.RATE = RAISE(RET.DATA<BAND.RATE.FLD,BDATE>)
            END ELSE          ;* Basic rate change.
*--- Populate the rate and amount from the recent rate change
*--- if they are empty.
                FOR BAMT = 1 TO NO.OF.BANDS
                    IF RET.DATA<BAND.AMT.FLD,BDATE,BAMT> = '' THEN
                        RET.DATA<BAND.AMT.FLD,BDATE,BAMT> = PREV.BAND.AMT<1,BAMT>
                    END
                    IF RET.DATA<BAND.RATE.FLD,BDATE,BAMT> = '' THEN
                        RET.DATA<BAND.RATE.FLD,BDATE,BAMT> = PREV.BAND.RATE<1,BAMT>
                    END
                NEXT BAMT
            END
        END
    REPEAT
    RETURN

*
END

