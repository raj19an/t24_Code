* Version 1 13/04/00  GLOBUS Release No. G14.0.00 03/07/03
*-----------------------------------------------------------------------------
* <Rating>-97</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE BR.EXP.ACC.BAL(ID)
*-----------------------------------------------------------------------------
* Mutli-threaded record routine for the service BR.EXP.ACC.BAL
*
* Exports a record containing Account ID/Balances for branch databases.
* It should accept a list of accounts as specified in the ID parameter and write out the
* account id's and ONLINE.CLEAR.BLALANCE from the account record.  The incoming
* parameter will contain the sequence number, account id's.
*-----------------------------------------------------------------------------
* Modification History:
*
* 28/08/06 - EN_10003058
*            Creation
*
* 16/04/07 - CI_10048239
*            Export the account balances prefixed by lead company code
*            Ref: HD0705884
*
* 20/05/11 - Enhancement - 182581 / Task- 191536
*            Moving Balances to ECB from Account Balance Fields.
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_BR.EXP.ACC.BAL.COMMON
    $INSERT I_F.ACCOUNT
    $INSERT I_F.BR.PARAMETER
    $INSERT I_BATCH.FILES
    $INSERT I_BR.COMMON
    $INSERT I_AccountService_OnlineClearedBalance
*
*-----------------------------------------------------------------------------
*
*** <region name= Control.list logic>
    BEGIN CASE
        CASE CONTROL.LIST<1,1> = 'CHECK.DIR.EXISTS'   ;* if creation of the export path
            GOSUB CHECK.DIR.EXISTS          ;* check and create
        CASE OTHERWISE    ;* if the export of the acc balances
            GOSUB EXPORT.AC.BAL   ;* export the acc balance
    END CASE
    RETURN
*** </region>
*-----------------------------------------------------------------------------
EXPORT.AC.BAL:
*** <region name= EXPORT ACCOUNT BALANCES>

    GOSUB INITIALISE          ;* intialise
    GOSUB DO.EXPORT ;* do the export

    RETURN
*** </region>
*-----------------------------------------------------------------------------
INITIALISE:
*** <region name= Initialise>
*ID is effectively a record simply delimited differenlt
    ACCOUNT.ID.LIST = ID
    ACCOUNT.ID.LIST = CHANGE(ACCOUNT.ID.LIST, ":", FM)      ;* change the delimiters
    ACCOUNT.ID.LIST = CHANGE(ACCOUNT.ID.LIST, "/", VM)      ;* change the delimiters
    FILE.SEQUENCE = ACCOUNT.ID.LIST<1>
    COMP.ID = FIELD(CONTROL.LIST<1,1>,'*',2)      ;* company.id

    EXPORT.ID = COMP.ID : '.' :'AC.BAL.' :TODAY:'.':FILE.SEQUENCE          ;* the id seq of the export data

    R.EXPORT = ''

    THIS.ROUTINE.NAME = 'BR.EXP.ACC.BAL'

    IF NOT(BR$FN.EXPORT) THEN ;* if for the first time, load the export path into the common
        BR$FN.EXPORT = BR$R.BR.PARAMETER<BR.PAR.EXP.ACC.BAL.LOC>:'/':'BR.ACC.BAL.':TODAY  ;* as mentioned in Parameter file:/BR.ACC.BAL.<TODAY>
        GOSUB OPEN.THE.EXPORT.PATH      ;* open the export path and load the file pointer into memory
    END

    FN.ACCOUNT = 'F.ACCOUNT'  ;* initialise
    F.ACCOUNT = ''  ;* initialise

    RETURN
*** </region>
*-----------------------------------------------------------------------------
DO.EXPORT:
*** <region name= BR.EXPORT>
    AC.ID.COUNT = DCOUNT(ACCOUNT.ID.LIST<2>, VM)

    FOR IDX.ACCOUNT = 1 TO AC.ID.COUNT  ;* for every acc in the bunch
        YERR = ''
        R.ACCOUNT = ''
        ACCOUNT.ID = ACCOUNT.ID.LIST<2, IDX.ACCOUNT>        ;* get the acc no
        CALL F.READ(FN.ACCOUNT, ACCOUNT.ID, R.ACCOUNT, F.ACCOUNT, YERR)         ;* read the account record

        IF YERR THEN          ;* if unable to read
            TEXT = YERR       ;* throw error
            CALL FATAL.ERROR(THIS.ROUTINE.NAME)   ;* fatal
        END

        *get balance using service routine.
        accountKey = ACCOUNT.ID
        response.Details = ''
        onlineClearedBal = ''
        CALL AccountService.getOnlineClearedBalance(accountKey, onlineClearedBal,response.Details)

        *Add data to export record
        R.EXPORT<1, -1> = ACCOUNT.ID
        IF NOT(onlineClearedBal<Balance.onlineClearedBal>) THEN       ;* if ONLINE.CLEARED.BAL is not there
            R.EXPORT<2, -1> = 0         ;* intead of NULL, say as zero
        END ELSE
            R.EXPORT<2, -1> = onlineClearedBal<Balance.onlineClearedBal>        ;* if anything in ONLINE.CLEARED.BAL
        END
    NEXT IDX.ACCOUNT

    IF R.EXPORT THEN
        GOSUB WRITE.EXP.FILE
    END
    RETURN
*----------------------------------------------------------------------------
WRITE.EXP.FILE:
***

*Write export record to file
    WRITE R.EXPORT TO BR$F.EXPORT, EXPORT.ID ON ERROR ;* write the bunch into the export file
    TEXT = "BR.CANT.WRITE.EXPORT.FILE"
    CALL FATAL.ERROR(THIS.ROUTINE.NAME)
    END
    R.EXPORT = ''

    RETURN
*** </region>
*-----------------------------------------------------------------------------
CHECK.DIR.EXISTS:
*** <region name= CHECK DIR EXISTS>
    PATH = BR$R.BR.PARAMETER<BR.PAR.EXP.ACC.BAL.LOC>:'/':'BR.ACC.BAL.':TODAY    ;* path for export

    CALL BR.CREATE.PATH('CHECK.PATH',PATH)        ;* check whether the path is fine
    IF ETEXT THEN   ;* incase the directory is not available
        ETEXT = ''
        CALL BR.CREATE.PATH('CREATE.PATH',PATH)   ;* create it
        IF ETEXT THEN
            TEXT = ETEXT
            CALL FATAL.ERROR("BR.EXPORT")
        END
    END ELSE
        BR$FN.EXPORT = PATH   ;*  if the dir exists
        GOSUB OPEN.THE.EXPORT.PATH      ;* try to open it and set the file variable
        CALL EB.CLEAR.FILE(BR$FN.EXPORT,BR$F.EXPORT)        ;* clear the contents of that directory
    END

    RETURN
*** </region>
*-----------------------------------------------------------------------------
OPEN.THE.EXPORT.PATH:
*** <region name= OPEN.THE.EXPORT.PATH>

    OPEN '',BR$FN.EXPORT TO BR$F.EXPORT ELSE      ;* open the diretory path and set the file variable
        TEXT = 'EB-CANT.OPEN':FM:BR$FN.EXPORT
        CALL FATAL.ERROR("BR.EXPORT")
    END

    RETURN
*** </region>
*-----------------------------------------------------------------------------
    END

