*-----------------------------------------------------------------------------
* <Rating>114</Rating>
*-----------------------------------------------------------------------------
* This subroutine is attached to the NOFILE enquiry AA.ARRANGEMENTS.MONTHLY.AMT and AA.ARRANGEMENTS.MONTHLY.CNT
* This routine will select the list of arrangements whose start date falls on the current month and counts
* them product wise.
* The final array will contain the Number of arrangements by product, product, product group and Loan amount.
*=================================================================================================================
*                            M O D I F I C A T I O N S
*=================================================================================================================
*
* 05/06/09    - GLOBUS_EN_10004140
*               First Version
*
* 25/06/09      GLOBUS_BG_100024269
*               Count was wrong
*------------------------------------------------------------------------------------------------------------------

    SUBROUTINE E.MB.GET.THIS.MONTH.ARR(FINAL.ARR)

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.AA.ARRANGEMENT
    $INSERT I_DAS.COMMON
    $INSERT I_DAS.AA.ARRANGEMENT
    $INSERT I_DAS.AA.ARRANGEMENT.NOTES

    GOSUB INITIALISE
    GOSUB PROCESS
    O.DATA = TEMP.O.DATA

    RETURN

************
INITIALISE:
************
* Initialisations done here

    FN.AA.ARRANGEMENT = "F.AA.ARRANGEMENT"
    F.AA.ARRANGEMENT = ""

    CALL OPF(FN.AA.ARRANGEMENT,F.AA.ARRANGEMENT)
    ARR.CNT = 0     ;*BG_100024269
    ARR.LOAN.AMT = 0
    TEMP.O.DATA = O.DATA
    RETURN

*********
PROCESS:
*********
* Get the year and month from today's date and select the list of arrangements which has the
* start date like and count the number of arrangements product wise.

    MY.ARGS = TODAY[1,6]:"..."

    TABLE.SUFFIX = ""
    DAS.LIST = DAS.AA.ARRANGEMENT$START.DATE

    CALL DAS("AA.ARRANGEMENT",DAS.LIST,MY.ARGS,TABLE.SUFFIX)

    LOOP

        REMOVE AA.ARR.ID FROM DAS.LIST SETTING AA.POS
    WHILE AA.ARR.ID:AA.POS

        CALL F.READ(FN.AA.ARRANGEMENT,AA.ARR.ID,R.ARR.REC,F.AA.ARRANGEMENT,R.ERR)
        IF NOT(R.ERR) THEN
* to display only the lending products
            IF R.ARR.REC<AA.ARR.PRODUCT.LINE> EQ "LENDING" THEN
                IF R.ARR.REC<AA.ARR.LINKED.APPL> EQ "ACCOUNT" THEN

                    ARR.PRODUCT = R.ARR.REC<AA.ARR.PRODUCT>
                    ARR.PRODUCT.GROUP = R.ARR.REC<AA.ARR.PRODUCT.GROUP>

                    IF ARR.CNT = 0 THEN

                        ARR.PRODUCT.PREVIOUS = ARR.PRODUCT
                        ARR.PRODUCT.GROUP.PREVIOUS = ARR.PRODUCT.GROUP

                    END

* Break on change of product and form the array

                    IF ARR.PRODUCT.PREVIOUS NE ARR.PRODUCT THEN
                        FINAL.ARR<-1> = ARR.CNT:"*":ARR.PRODUCT.GROUP.PREVIOUS:"*":ARR.PRODUCT.PREVIOUS:"*":ARR.LOAN.AMT
                        ARR.CNT = 0
                        ARR.LOAN.AMT = 0
                    END

                    AA.ACCT.NO = R.ARR.REC<AA.ARR.LINKED.APPL.ID>
                    O.DATA = AA.ACCT.NO
                    CALL E.MB.GET.ARR.TOTCOMMITMENT
                    ARR.LOAN.AMT += O.DATA

                    ARR.PRODUCT.PREVIOUS = ARR.PRODUCT
                    ARR.CNT+=1          ;*BG_100024269

                END
            END
        END
    REPEAT
    FINAL.ARR<-1>=ARR.CNT:"*":ARR.PRODUCT.GROUP:"*":ARR.PRODUCT:"*":ARR.LOAN.AMT

    RETURN

