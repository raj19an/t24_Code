*-----------------------------------------------------------------------------
*-----------------------------------------------------------------------------
* <Rating>64</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EBC.TEST.TOOL(REC.ID)
*-----------------------------------------------------------------------------
* The tool aims at testing the updation of EB.CONTRACT.BALANCES for the modules
* that gets converted to update it.
* Record routine processes according to the control.list
* If control.list is 'PREPARE', then calls the relevant routine to create the
* output file. The Id of the flat file would be FXXX.RE.CRF.ReportName
* If control.list is DICT, builds the dictionary. IF control.list is ECBCONSOL,
* Process the Cal.key which is the incoming parameter.For that CAL, the contracts/accounts
* under it is got and for each of the contracts/accounts, a ID is formed with each of the
* asset types in cal and is passed to RE.OUTPUT.EXTRACT to write the Info into the flat file
* The parameter passed to RE.OUTPUT.EXTRACT is in the format,
* REC.ID =EcbReportName*CCY*CAL*CONTRACTID*ASSETTYPE
*
*-----------------------------------------------------------------------------
* MODIFICATION HISTORY
************************
* 21/09/07 - BG_100015250
*            Changes done to cater for correct results during FX to ECB testing.
*
********************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_BATCH.FILES
    $INSERT I_F.RE.EXTRACT.PARAMS
    $INSERT I_F.RE.STAT.REPORT.HEAD
    $INSERT I_F.DATES
    $INSERT I_F.SPF
    $INSERT I_EBC.TEST.TOOL.COMMON
    $INSERT I_F.CONSOLIDATE.ASST.LIAB
    $INSERT I_F.FOREX

    GOSUB INITIALISE
    GOSUB DETERMINE.PROCESS

    RETURN
*-----------------------------------------------------------------------------
INITIALISE:
*----------

    ACTION.CHECK = CONTROL.LIST<1,1>["-",1,1]     ;* Action
    REP.NAME = REC.ID['*',1,1]          ;*Report Name
    YCAL.KEY = REC.ID['*',2,1]          ;*CAL key

    RETURN
*-----------------------------------------------------------------------------
DETERMINE.PROCESS:
*-----------------
    BEGIN CASE

    CASE ACTION.CHECK = "PREPARE"
        CALL RE.OUTPUT.EXTRACT.PREPARE.FILE(REC.ID)

    CASE ACTION.CHECK = "DICT"
        CALL RE.OUTPUT.EXTRACT.BUILD.DICT(REC.ID)

    CASE ACTION.CHECK = "ECBCONSOL"

        CALL RE.EXTRACT.APP.KEYS(YCAL.KEY,"",YCONT.LIST)
        R.CONSOL.REC = '' ; ERR = ''

        CALL F.READ(FN.CONSOLIDATE.ASST.LIAB,YCAL.KEY,R.CONSOL.REC,FV.CONSOLIDATE.ASST.LIAB,ERR)
        YASSET.TYPE.LIST = R.CONSOL.REC<RE.ASL.TYPE>
        YASSET.COUNT = DCOUNT(YASSET.TYPE.LIST,VM)

        LOOP
            REMOVE YCONTRACT.ID FROM YCONT.LIST SETTING YCAL.ID
        WHILE YCONTRACT.ID:YCAL.ID
            FOR YASSET = 1 TO YASSET.COUNT
                YPROCEED = 1

                IF (YCONTRACT.ID[1,2] EQ 'FX') AND (YCONTRACT.ID[2] NE '.S') AND (YCONTRACT.ID[2] NE '.B') THEN
                    GOSUB CHECK.FOREX
                END

                IF NOT(YPROCEED) THEN
                    CONTINUE
                END

                YREPORT.ID = REP.NAME:'*':R.CONSOL.REC<RE.ASL.CURRENCY>:'*':YCAL.KEY:'*':YCONTRACT.ID:'*':YASSET.TYPE.LIST<1,YASSET>
                CALL RE.OUTPUT.EXTRACT(YREPORT.ID)

            NEXT YASSET
        REPEAT

    END CASE

    RETURN
*-----------------------------------------------------------------------------
CHECK.FOREX:
************
* Changes done below for FX, to append the correct asset type for each cal key.
* ie. Find if the cal is for BUY/SELL side of the particular FX by reading the FX record and append
* only BUY asset types if the CAL is for Buy ccy and only SELL asset type otherwise when forming the
* YREPORT.ID.This would avoid appending Sell&Buy asset types for the same contract and same cal.
* This fix is needed in the Pre SAR area.

    YR.FOREX = '' ; YERR = '' ; YBUY.FLAG = 0
    CALL F.READ(FN.FOREX,YCONTRACT.ID,YR.FOREX,FV.FOREX,YERR)

    IF YR.FOREX<FX.CURRENCY.BOUGHT> = FIELD(YCAL.KEY,'.',4) THEN
        YBUY.FLAG = 1
    END ELSE
        IF YR.FOREX<FX.CURRENCY.SOLD> = FIELD(YCAL.KEY,'.',4) THEN
            YBUY.FLAG = 0
        END
    END

    IF YBUY.FLAG THEN
        IF YASSET.TYPE.LIST<1,YASSET>[3] EQ 'BUY' ELSE
            YPROCEED = 0
        END
    END ELSE
        IF YASSET.TYPE.LIST<1,YASSET>[3] MATCHES 'SEL':VM:'ELL' ELSE
            YPROCEED = 0
        END
    END
    RETURN
*************************************************************************************

END

