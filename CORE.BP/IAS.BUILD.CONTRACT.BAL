*-----------------------------------------------------------------------------
* <Rating>482</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE IAS.BUILD.CONTRACT.BAL(APPLID.CONTID.STATUS)

*************************************************************************
* Modification History :
*
* 16/06/03 - EN_10001867
*            New Processing Program for IAS Enhancement.
*
* 10/07/03 - BG_100004652
*            Made changes to process when the variable
*            IAS$REBUILD.IND is set,when it comes from
*            IAS.BUILD.CONT.BALANCES.RUN.
* 28/08/03 - EN_10001979
*            Call IAS.UPDATE.HEDGE.GROUP if HEDGE.GROUP &
*            HEDGE.TYPE are there in IAS.CONTRACT.BALANCES record.
* 04/12/03 - BG_100005760
*            A small Bug fix to correct the F.READ Statement in the para
*            READ.IAS.PARAMETER.
*
* 12/05/05 - BG_100006438
*               Changes for transactions with  BASE application.(ex SEC.TRADE)
*
* 24/08/04 - BG_100007117
*            In PROCESSING.FOR.SC para,changing FM to VM in FLD.VALUE, as FLD.VALUE is commonly
*            used in many places in this routine with VM.
*
* 03/09/04 - BG_100007021 & BG_100007560
*            IAS Reclassification not working.
*            Static changes updation in ICB.
*
* 13/09/04 - EN_10002335
*             Multi keys
*
* 04/11/04 - BG_100007606
*              Bug fixes for MULITKEYS & CRF LINK
*
* 02/02/05 - EN_100002413
*            IAS - generic accting for FX.
*
* 18/01/06 - CI_10038282
*            Bug fixes for ICB update of SC transactions.
*
* 21/09/07 - BG_100015244
*            Account for BUT/SELL in FX id.
*
* 18/05/09 - CI_10062901
*            IAS.PERFORM.REVAL.ACCTNG is called to raise reversal entries for REV action.
*            For reversals, earlier made postings would be reversed irrespective of ACCTNG.STAGE in
*            IAS.AMOUNT.TYPE.
*
* 07/07/09 - BG_100024392
*            While raising entries in IAS.PERFORM.REVAL.ACCTNG, lead company id is wrongly populated
*            for contracts belonging to Branch Company ans so ECB is updated with wrong company code
*            for IA contracts.
*
* 26/09/2010 - DEFECT 88311 / TASK 91434
*              Read the IAS.CONTRACT.BALANCES with correct id when base id exists
*
* 03/01/11 - DEFECT 124544 / TASK 125051
*            During MOD, check whether the previous IAS.CONTRACT.BALANCES record exists.
*            If record does not exist then return, to avoid null record write in IAS.CONTRACT.BALANCES.
*
*************************************************************************
*
* This is the Main Program which is called to update the file IAS.
* CONTRACT.BALANCES. It is called with 1 Parameter.
*
* This Program can be called :
*
* (1)  - Online from AUTH.RECORD.WRITE - through the Program IAS.
*        CONTRACT.UPDATE if the TRIGGER.UPD.AT.AUT flag in the IAS.
*        APPLICATION.PARAM record is set to 'Y'.
*
* (2)  - Online from the Verify Template IAS.BUILD.CONT.BALANCES.
*
* (3)  - At EOD from the Batch Process -
*
* Input Parameter : - One Parameter in the format :
*   CALLING.APPLN*CONTRACT.ID*STATUS*BASE.ID where
*

* CALLING.APPLN   - This is the APPLICATION for which the CONTRACT.
*                   BALANCES should get updated.
*
* CONTRACT.ID     -  Hold the Contract ID say FX000001,SC0000001
*
*
* STATUS  - This can have the following values:
*           REV - This is passed Online from AUTH.RECORD.WRITE, after the
*                 DELETE from the LIVE file.
*           INPUT - This is passed Online from AUTH.RECORD.WRITE, after
*                    the WRITE to the LIVE File.
*           MAT - Passed from the EOD Job IAS.MATURE.CONTRACTS.SELECT.
*
*           MOD - Passed from IAS.SCHED.PROCESSING - where calculations have to be repeated.
*
* BASE.ID - ID of the base application if present
*
* Ex for Mulitkeys , the id will be of the form - FOREX-BUY*FX0331100003*INPAUT*FX0331100003
* where first part is the sub application type , next one is the contract/transaction id,
* next one is the mode and last one is the base application.
*
*************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_IAS.BUILD.CONTRACT.BAL.COMMON
    $INSERT I_F.IAS.APPLICATION.PARAM
    $INSERT I_F.STANDARD.SELECTION
    $INSERT I_F.IAS.CONTRACT.BALANCES
    $INSERT I_F.IAS.PARAMETER
    $INSERT I_F.SEC.ACC.MASTER
    $INSERT I_F.SEC.TRANS.INFO
    $INSERT I_F.SC.TRADING.POSITION
    $INSERT I_F.SEC.TRADE
    $INSERT I_BATCH.FILES

************************** Main Processing Section ********************

    GOSUB SETUP.ENV

    IF MULTIKEYS AND NOT(APPL.PARAM.TYPE) THEN
        RETURN      ;* Need not process for Multikey main type
    END

    GOSUB PROCESS.CONTRACT

    IF SAVE.COMPANY THEN      ;* Load company details if changed inside
        CALL LOAD.COMPANY(SAVE.COMPANY)
    END

    RETURN

*---------
SETUP.ENV:
*---------

    SAVE.COMPANY = ''         ;* To store ID.COMPANY
    BASE.APPL = ''
    IF NOT(RUNNING.UNDER.BATCH) THEN
        CALL IAS.BUILD.CONTRACT.BAL.LOAD
    END ELSE
        MULTIKEYS = ''
    END

    CALLING.APPLN = APPLID.CONTID.STATUS['*',1,1]

    Y.STATUS = APPLID.CONTID.STATUS['*',3,1]

    APPL.PARAM.TYPE = ''
    R.IAS.APPLICATION.PARAM = ''

    CALL IAS.GET.APPLICATION.PARAM(CALLING.APPLN,R.IAS.APPLICATION.PARAM)

    IF NOT(R.IAS.APPLICATION.PARAM) THEN
        RETURN
    END

    BASE.APPL.IN.IASPARAM = R.IAS.APPLICATION.PARAM<IAS.AP.BASE.APPLICATION>    ;* BASE.APPLICATION in the IAS.PARAM.REC

    BASE.KEY = R.IAS.APPLICATION.PARAM<IAS.AP.BASE.KEY>     ;* BASE.KEY in the IAS.PARAM.REC


*--- If a BASE.APPLICATION is specified in the IAS.PARAM Record then use
*--- that APPLICATION as the BASE.APPL and use the BASE.KEY specified
*--- there , which will be the ID of the BASE.APPLICATION and also the
*--- ID of the IAS.CONTRACT.BALANCES File for which the Processing is
*--- to happen.It has to be a valid field in the MAIN APPLICAITON File.

    IF BASE.APPL.IN.IASPARAM AND BASE.KEY THEN
        BASE.APPL = BASE.APPL.IN.IASPARAM
    END

    IF INDEX(APPLID.CONTID.STATUS,'*',3) THEN
        BASE.ID = APPLID.CONTID.STATUS['*',4,1]
        IF COUNT(BASE.ID,"-") EQ 1 THEN
            BASE.ID = FIELD(BASE.ID,'-',1)
        END
    END ELSE
        BASE.ID = ''
    END

    IF MULTIKEYS THEN
        SAVE.CALLING.APPLN = CALLING.APPLN
        IF INDEX(CALLING.APPLN,'-',1) THEN
            CALLING.APPLN = FIELD(CALLING.APPLN,'-',1)
        END
        APPL.PARAM.TYPE = FIELD(SAVE.CALLING.APPLN,'-',2)
        IF BASE.ID THEN
            TRAN.ID = BASE.ID
        END
        RECORD.ID = APPLID.CONTID.STATUS['*',2,1] ;* id of ICB
        IF INDEX(RECORD.ID,'-',1) THEN
            TRAN.ID = FIELD(RECORD.ID,'-',1)
        END ELSE
            TRAN.ID = RECORD.ID
        END
        IF APPL.PARAM.TYPE THEN
            RECORD.ID = APPLID.CONTID.STATUS['*',2,1]:'-':APPL.PARAM.TYPE
        END
    END ELSE
        TRAN.ID = APPLID.CONTID.STATUS['*',2,1]
        IF BASE.ID THEN
            RECORD.ID = BASE.ID
        END ELSE
            RECORD.ID = TRAN.ID
        END
    END

    IF RUNNING.UNDER.BATCH AND (Y.STATUS <> 'GCHANGE' AND Y.STATUS <> 'MOD') THEN
        IF MULTIKEYS THEN
            CONTRACT.PENDING.ID = FIELD(APPLID.CONTID.STATUS,'*',1,2):'*':BASE.ID
        END ELSE
            CONTRACT.PENDING.ID = FIELD(APPLID.CONTID.STATUS,'*',1,2)
            IF BASE.ID THEN
                CONTRACT.PENDING.ID:='*':BASE.ID
            END
        END
        CALL F.DELETE(FN.IAS.CONTRACTS.PENDING, CONTRACT.PENDING.ID)
    END

* If this is called on verifying IAS.BUILD.CONT.BALANCES,
* then Y.STATUS will be REVERSE.Since its validated against
* REV,changed REVERSE to REV.
    IF IAS$REBUILD.IND THEN
        IF Y.STATUS EQ "REVERSE" THEN
            Y.STATUS = "REV"
        END
    END

    FLD.SING.MULT = '' ; APPL.MULTIVALUE = ''
    R.RECORD.BASE = '' ; ACTION = '' ; R.PRODUCT.GROUP = ''

    RETURN

*---------------------
PROCESS.CONTRACT:
*---------------------

    FN.APPLN.FILE = 'F.':CALLING.APPLN
    F.APPLN.FILE = ''
    CALL OPF(FN.APPLN.FILE,F.APPLN.FILE)

*--- Read the Main APPLICATION Record.

    BEGIN CASE

        CASE Y.STATUS = 'GCHANGE'
            CONTRACT.BAL.ID = RECORD.ID
            CALL F.READ(FN.IAS.GROUP.CHANGE.CONTRACTS, CONTRACT.BAL.ID, R.REC,F.IAS.GROUP.CHANGE.CONTRACTS,ER)

            IF R.REC<3> THEN
                RECORD.ID = TRAN.ID
                TRAN.ID = R.REC<1>
                BASE.APPL = R.REC<3>
                R.REC<4> = APPL.MULTIVALUE
            END
            R.RECORD.APPL = ''
            CALL F.READ(FN.APPLN.FILE,RECORD.ID,R.RECORD.APPL,F.APPLN.FILE,RET.ERR)
            GOSUB BUILD.CONTRACT.BALANCES

        CASE Y.STATUS = 'MOD' AND BASE.APPL.IN.IASPARAM

            R.RECORD.APPL = '' ; RET.ERR = ''
            CALL F.READ(FN.APPLN.FILE,TRAN.ID,R.RECORD.APPL,F.APPLN.FILE,RET.ERR)
            GOSUB BUILD.CONTRACT.BALANCES

        CASE 1
            R.RECORD.APPL = '' ; RET.ERR = ''
            CALL F.READ(FN.APPLN.FILE,TRAN.ID,R.RECORD.APPL,F.APPLN.FILE,RET.ERR)
            GOSUB BUILD.CONTRACT.BALANCES

    END CASE

    RETURN

*-----------------------
BUILD.CONTRACT.BALANCES:
*-----------------------
*--> Check base contract company code and call load company according to
* the base contract.

    R.STANDARD.SELECTION = ''
    CALL GET.STANDARD.SELECTION.DETS(CALLING.APPLN,R.STANDARD.SELECTION)
    IF R.STANDARD.SELECTION THEN
        FIELD.NME = "CO.CODE"
        CO.FIELD.NO = ''
        DATA.TYPE = ''
        ERR.MSG = ''
        YYAF = '' ; YYAV = '' ; YYAS = ''
        CALL FIELD.NAMES.TO.NUMBERS(FIELD.NME,R.STANDARD.SELECTION,CO.FIELD.NO,YYAF,YYAV,YYAS,DATA.TYPE,ERR.MSG)
        CURR.COMP = R.RECORD.APPL<CO.FIELD.NO>
        IF ID.COMPANY NE CURR.COMP THEN
            SAVE.COMPANY = ID.COMPANY
            CALL LOAD.COMPANY(CURR.COMP)
        END
    END

    GOSUB READ.RECORD.BASE
    GOSUB READ.CONTRACT.BALANCES

    REBUILD.AMT = ''

    IF Y.STATUS = 'MOD' AND BASE.APPL.IN.IASPARAM  THEN
        *       TRAN.ID = ''
        IF R.CONTRACT.BALANCES EQ '' THEN
            RETURN
        END
        R.RECORD.APPL = ''
        APPL.MULTIVALUE = ''
        PRODUCT.GROUP = R.CONTRACT.BALANCES<IAS.CB.ACTUAL.GROUP>
        R.PRODUCT.GROUP = ''
        ACTION = Y.STATUS
        CALL F.READ(FN.IAS.PRODUCT.GROUP,PRODUCT.GROUP,R.PRODUCT.GROUP,F.IAS.PRODUCT.GROUP,GRP.ERR)
        GOSUB BALANCES.BUILD
        RETURN
    END
    GOSUB DETERMINE.ACTION
    PRODUCT.GROUP = '' ; R.PRODUCT.GROUP = ''

    CALL IAS.CALC.PRODUCT.GROUP(R.IAS.APPLICATION.PARAM,CALLING.APPLN,TRAN.ID,R.RECORD.APPL,APPL.MULTIVALUE,BASE.APPL,BASE.ID,R.RECORD.BASE,PRODUCT.GROUP,R.PRODUCT.GROUP)

    IF NOT(R.PRODUCT.GROUP) THEN
        * No need to build ICB , just exit setting EXTEXT.
        ETEXT = " NO PRODUCT GROUP CALCULATED "
    END

    BEGIN CASE
        CASE ACTION = 'BUILD'
            IF R.PRODUCT.GROUP THEN
                R.CONTRACT.BALANCES<IAS.CB.ACTUAL.GROUP> = PRODUCT.GROUP
                GOSUB PROCESS.BUILD
                GOSUB BALANCES.BUILD
            END

        CASE ACTION = 'MODIFY'

            * there may be static changes done to the contract - to be in safer side
            * rebuild the balances record again with the static info

            IF RUNNING.UNDER.BATCH AND BATCH.INFO<3> = 'IAS.BUILD.CONTRACT.BAL' THEN
                GOSUB PROCESS.BUILD
            END

            IF  R.CONTRACT.BALANCES<IAS.CB.ACTUAL.GROUP> <> PRODUCT.GROUP AND R.IAS.APPLICATION.PARAM<IAS.AP.CHANGE.ACT.GROUP> = 'YES' THEN
                R.RECORD = ''
                IF NOT(RUNNING.UNDER.BATCH) THEN
                    R.RECORD<1> = TRAN.ID
                    R.RECORD<2> =CALLING.APPLN
                    IF  BASE.APPL.IN.IASPARAM THEN
                        R.RECORD<3> = BASE.APPL.IN.IASPARAM
                        R.RECORD<4> = APPL.MULTIVALUE
                    END
                    CALL F.WRITE(FN.IAS.GROUP.CHANGE.CONTRACTS, RECORD.ID, R.RECORD)
                    RETURN
                END ELSE

                    * If Reclassifaction takes place...
                    * Below part raises the reversal entries for the old group
                    * So assign Y.STATUS to GCHANGE & ACTION to REV

                    SAVE.Y.STATUS = Y.STATUS
                    Y.STATUS = 'GCHANGE'
                    ACTION = 'REV'
                    GOSUB BALANCES.BUILD
                    CURR.STATUS = R.CONTRACT.BALANCES<IAS.CB.STATUS>
                    R.CONTRACT.BALANCES<IAS.CB.STATUS> = 'REV'
                    R.CONTRACT.BALANCES<IAS.CB.RECORD.STATUS> = 'REVE'    ;* assign this b'cos EOD.CONSOL.UPDATE checks for this status.

                    CALL IAS.PERFORM.REVAL.ACCTNG(RECORD.ID,R.CONTRACT.BALANCES)

                    IAS.CONT.BAL.ID = RECORD.ID

                    IF APPL.PARAM.TYPE <> "" THEN
                        IAS.CONT.BAL.ID = IAS.CONT.BAL.ID:'-':APPL.PARAM.TYPE
                    END

                    CALL IAS.UPDATE.CONTRACT.BALANCES(R.CONTRACT.BALANCES.OLD,R.CONTRACT.BALANCES,IAS.CONT.BAL.ID)

                    R.CONTRACT.BALANCES.OLD = R.CONTRACT.BALANCES
                    R.CONTRACT.BALANCES<IAS.CB.STATUS> = CURR.STATUS

                    IF SAVE.Y.STATUS THEN
                        Y.STATUS = SAVE.Y.STATUS
                    END

                    IF PRODUCT.GROUP THEN
                        R.CONTRACT.BALANCES<IAS.CB.CALCULATED.GROUP> = PRODUCT.GROUP
                        R.CONTRACT.BALANCES<IAS.CB.ACTUAL.GROUP> = PRODUCT.GROUP
                        ACTION = 'MODIFY'
                        REBUILD.AMT = 1     ;* when product group changes , corresponding amount groups are also to be recalculted.
                        GOSUB BALANCES.BUILD
                    END

                END
            END ELSE
                R.CONTRACT.BALANCES<IAS.CB.CALCULATED.GROUP> = PRODUCT.GROUP
                GOSUB BALANCES.BUILD
            END

        CASE 1
            GOSUB BALANCES.BUILD

            IF ACTION = 'REV' THEN

                CALL IAS.PERFORM.REVAL.ACCTNG(RECORD.ID,R.CONTRACT.BALANCES)

                CALL F.WRITE(FN.IAS.CONTRACT.BALANCES, IAS.CONT.BAL.ID, R.CONTRACT.BALANCES)

            END

    END CASE

    RETURN

*-------------
BALANCES.BUILD:
*-------------

    ERR.MSG = ''

    CALL IAS.DEF.PRODUCT.GROUP.INFO(CALLING.APPLN,TRAN.ID,R.RECORD.APPL,APPL.MULTIVALUE,BASE.APPL,RECORD.ID,R.RECORD.BASE,R.CONTRACT.BALANCES,PRODUCT.GROUP,R.PRODUCT.GROUP,ACTION,R.IAS.APPLICATION.PARAM,ERR.MSG)

* RECLASSIFICATION: When product group changes , corresponding amount types are also to be
* recalculated. So change ACTION to BUILD & resign it back after building balances.

    IF REBUILD.AMT AND ACTION = 'MODIFY' THEN
        SAVE.ACTION = ACTION
        ACTION = 'BUILD'
    END

    CALL IAS.UPDATE.BALANCES.INFO(R.IAS.APPLICATION.PARAM,CALLING.APPLN,TRAN.ID,R.RECORD.APPL,APPL.MULTIVALUE,BASE.APPL,RECORD.ID,R.RECORD.BASE,R.CONTRACT.BALANCES,PRODUCT.GROUP,R.PRODUCT.GROUP,ACTION)

    IF REBUILD.AMT THEN
        ACTION = SAVE.ACTION
    END

    IF Y.STATUS = 'MOD' OR Y.STATUS = 'GCHANGE' THEN
        R.CONTRACT.BALANCES<IAS.CB.STATUS> = 'CUR'
    END ELSE
        R.CONTRACT.BALANCES<IAS.CB.STATUS> = Y.STATUS
        IF Y.STATUS = 'REV' THEN
            * assign this b'cos EOD.CONSOL.UPDATE checks for this status.
            R.CONTRACT.BALANCES<IAS.CB.RECORD.STATUS> = 'REVE'
        END
    END

    IF Y.STATUS <> 'MOD' THEN ;* For schedule processing write after doing accounting
        IF MULTIKEYS THEN
            IAS.CONT.BAL.ID = RECORD.ID
        END ELSE
            IF BASE.APPL THEN
                IAS.CONT.BAL.ID = BASE.ID
            END ELSE
                IAS.CONT.BAL.ID = RECORD.ID
                IF APPL.PARAM.TYPE <> "" THEN
                    IAS.CONT.BAL.ID = IAS.CONT.BAL.ID:'-':APPL.PARAM.TYPE
                END
            END
        END
        CALL IAS.UPDATE.CONTRACT.BALANCES(R.CONTRACT.BALANCES.OLD,R.CONTRACT.BALANCES,IAS.CONT.BAL.ID)
    END ELSE
        IF MULTIKEYS THEN
            IAS.CONT.BAL.ID = RECORD.ID
        END ELSE
            IF BASE.APPL THEN
                IAS.CONT.BAL.ID = BASE.ID
            END ELSE
                IAS.CONT.BAL.ID = RECORD.ID
                IF APPL.PARAM.TYPE <> "" THEN
                    IAS.CONT.BAL.ID = IAS.CONT.BAL.ID:'-':APPL.PARAM.TYPE
                END
            END
        END
        CALL F.WRITE(FN.IAS.CONTRACT.BALANCES, IAS.CONT.BAL.ID, R.CONTRACT.BALANCES)
    END

    IF R.CONTRACT.BALANCES<IAS.CB.HEDGE.GROUP> AND R.CONTRACT.BALANCES<IAS.CB.HEDGE.TYPE> THEN
        CALL IAS.UPDATE.HEDGE.GROUP(RECORD.ID,R.CONTRACT.BALANCES)
    END

    RETURN

*----------------
DETERMINE.ACTION:
*----------------

    BEGIN CASE

        CASE Y.STATUS = 'REV' OR Y.STATUS = 'MAT'
            ACTION = 'REV'


        CASE IAS$REBUILD.IND
            Y.STATUS = 'CUR'
            ACTION = 'BUILD'
            * When this program is called on verifying IAS.BUILD.CONT.BALANCES,
            * even if a record exists for the contract,it needs to rebuild;hence
            * initialises to ''.
            R.CONTRACT.BALANCES = '' ; R.CONTRACT.BALANCES.OLD = ''

        CASE R.CONTRACT.BALANCES = ''
            ACTION = 'BUILD'
            Y.STATUS = 'CUR'

        CASE 1
            ACTION = 'MODIFY'
            IF Y.STATUS ELSE
                Y.STATUS = 'CUR'
            END

    END CASE

    RETURN

*----------------
READ.RECORD.BASE:
*----------------

    IF BASE.APPL THEN
        FN.BASE.APPLN.FILE = 'F.':BASE.APPL
        F.BASE.APPLN.FILE = ''
        CALL OPF(FN.BASE.APPLN.FILE,F.BASE.APPLN.FILE)

        R.RECORD.BASE = '' ; BASE.ERR = ''
        CALL F.READ(FN.BASE.APPLN.FILE,BASE.ID,R.RECORD.BASE,F.BASE.APPLN.FILE,BASE.ERR)
    END

    RETURN

*----------------------
READ.CONTRACT.BALANCES:
*----------------------

    R.CONTRACT.BALANCES = '' ; R.CONTRACT.BALANCES.OLD = ''
    CALL IAS.READ.CONTRACT.BALANCES(RECORD.ID,R.CONTRACT.BALANCES)
    R.CONTRACT.BALANCES.OLD = R.CONTRACT.BALANCES

    RETURN

*--------------------
PROCESS.BUILD:
*-------------------
    CALL IAS.UPDATE.STATIC.INFO(R.IAS.APPLICATION.PARAM,CALLING.APPLN,TRAN.ID,R.RECORD.APPL,APPL.MULTIVALUE,BASE.APPL,RECORD.ID,R.RECORD.BASE,R.CONTRACT.BALANCES,PRODUCT.GROUP,R.PRODUCT.GROUP,ACTION,"STATIC.BUILD")

    RETURN

*************************************************************************

    END
