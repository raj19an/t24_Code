* Version 47 08/06/01  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>261</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE JLMT.REP.LIAB.MOVE(TEMP.ID)
* EN_10000981 S/E
* The routine now accepts an argument
*------------------------------------------------------------------------
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.CUSTOMER
$INSERT I_F.LD.LOANS.AND.DEPOSITS
$INSERT I_F.LIMIT
$INSERT I_F.LIMIT.PARAMETER
$INSERT I_F.LIMIT.CHANGE
$INSERT I_F.LIMIT.DAILY.OS
$INSERT I_F.LIMIT.REFERENCE
$INSERT I_F.USER
***** GB9000240 BEGINS
$INSERT I_F.COMPANY
$INSERT I_F.COMPANY.CHECK
***** GB9000240 ENDS
$INSERT I_LIMIT.SROUTINE
*GB0101324 S
$INSERT I_F.DATES
$INSERT I_F.LIMIT.CHANGE.HIST
*GB0101324 E
$INSERT I_JLMT.REP.LIAB.MOVE.COMMON  ; *  EN_10001726 S/E
*
* 26/07/93 - GB9301229
*            Check the unauthorised file before removing the LIMIT from
*            the live file.
*
* 13/10/93 - GB9301431
*            Ensure LIMIT.ACT is updated when there are no outstandings
*
* 23/08/94 - GB9400937
*
*               Update the LI.COLLATERAL.MOVE file if the LIMIT.ID
*               changes , otherwise you will get an END.OF.DAY  error
*
* 13/09/95 - GB9501038
*            Further to pif GB9301229 the YCUST.LINE field is not being
*            cleared and the UNAU record processing is not being picked
*            up in later processing under Produce.Default.Message
*            paragraph
*
* 18/01/96 - GB9600073
*            Take the company menmonic from field 2 of the LIMIT.TXNS and
*            not field 5 for AC transactions
*
* 09/10/96 - GB9601412
*            When Change Liability numbers from LImit Change then in
*            the call to LIMIT.CHECK the full amts must be passed and
*            the Call is set that Limit check recalulates the
*            percentage amount.
*
*
* 08/08/97 - GB9700924
*            ING0102 - 10 Digit Customer Number
*
* 11/09/98 - GB9801133
*            Allow NET.OUTSTANDING flag to be changed.
*
*
* 11/11/98 - GB9801383
*             Remove the Unauthorised Record in LIMIT.CHANGE
*
* 9/12/98 - GB9801550
*
*           To solve the bug related to the pif GB9801383
*            Comma was missing in the Delete statement
*
* 01/08/00 - GB0000917
*            When using LIMIT.CHANGE app., the audit fields of the
*            limit record which has been changed are not updated
*            In addition, no history rec. is written.
*23/08/00 - GB0002068
*           jBASE changes.
*           Uses the VOC to resolve the field names in the SELECT
*           statement.
*           This must be changes to use the actual field names themselves.
*4/12/00  -  GB0003127
*            jBASE changes.
*            Uses the VOC to resolve the field names in the SELECT
*            statement. Corrections for the changes left out in GB0002068.
*
* 13/12/00 - GB0002739
*          Changes made to calculate the value of COLL.REQD.AMT
*          and PERIOD.AMT, if limit currency is changed.
*
*22/01/01 - GB0100147
* jBASE changes
*SELECTION OF items not found in the dictionary of the file
*LD.LOANS.AND.DEPOSITS is done.
*
*in this program.
*
* 17/05/01 - GB0101370
*       This modification was done to allow current and proposed limits
*       and update the limit on the effective date
*       The limit amount is enhanced by the amount in INCREASE.AMOUNT
*       If the LIMIT.CURRENCY differs from the INCREASE.CCY then
*       the increase currency is converted to the limit currency
*       and the INCREASE.AMOUNT is converted to the equivalent
*       in the limit currency
*
* 17/05/01 - GB0101324
*        LIMITCHANGE record gets deleted after updating the limit record.
*        To maintain a history of LIMIT.CHANGE, the record is written in
*        a live file LIMIT.CHANGE.HIST before deleting.
*
* 06/06/2001 - GB0101673
*         This job LIMIT.REP.LIAB.MOVE is attached to two processes
*         SYSTEM.LIMIT.EOD1 and SYSTEM.LIMIT.EOD. Changes made to
*         decide - job in any one process to be run, based on values
*         in the fields PROCS.LIMIT.SWEEP and BATCH.STAGE in
*         LIMIT.PARAMETER.
*
* 28/09/01 - CI_101764
*            Collateral Right not updated properly When the Attached
*            Limit reference is reversed at eod because of change in
*            Liability.This results Fatal Error in JLMT.COLLATERAL
*            in System.Limit.Eod.
*
* 18/12/01 - GLOBUS_EN_10000288
*          - The fields INCREASE.CCY and INCREASE.AMOUNT in LIMIT have
*          - been made multi valuable. When the limit currency changes
*          - these fields also need to be populated with the new currency
*          - and increase amount in the same
*
* 25/03/2002 - GLOBUS_CI_10001380
*              The limit liabilities double when there is a subproduct
*              level like for eg if there is a 2010 and 2011 line.
*              The program does not check limit at the 7th position.
*
* 16/07/02 - CI_10002691
*               Fix for EOD crash in SYSTEM.LIMIT.EOD when CUSTOMER.LIABILITY
*               is set to null in via LIMIT.CHANGE application for a customer
*               who previously had customer number in that field and an FX
*               contract is input on the same day.
*
* 13/08/02 - EN_10000981
*            Multi-Threading of the routine LIMIT.REP.LIAB.MOVE to
*            JLMT.REP.LIAB.MOVE. this is the Main Routine.
*
* 31/12/2002 - EN_10001552
*		Limit Updation at Different rates.
*		*********************************
*		pass limit.reference as the last parameter to LIMIT.CURR.CONV
*		for updating Limit Outstanding by rate speicified at Reference level.
*
* 31/01/03 - CI_10006054
*          - Updation of LIMIT.CHANGE$HIS file, when LIMIT.CHANGE rec.
*          - exists, is done prior to locating CO in the company rec.
*
* 01/02/03 - CI_10006588
*		When liablity of a customer is changed via LIMIT.CHANGE
*		application , for the customers who had their own liability,
*		limit records were not moved to history during batch.
*		([32~when no Outstanding amount is present)
*
*12/05/2003 - EN_10001726
*             Moved all the processing except reporting to
*             the new program LIMIT.REP.LIAB.MOVE.ONLINE which
*             is called online also to update the LIMIT.CHANGE
*             changes.
*
*31/03/2004 - EN_10002218
*             This Program Has Been Split Into Two Program Because
*             The COB Crash. System Is Printing The Report Through
*             Program JLMT.REP.LIAB.MOVE.PRINT.
*
*-------------------------------------------------------------------
*
      RUN.BATCH = ''                     ; * GB0101673 S
      CALL CHECK.BATCH.STAGE(RUN.BATCH)
      IF RUN.BATCH EQ 'N' THEN RETURN    ; * GB0101673 E

      GOSUB INITIALISE

      IF YR.LIMIT.CHANGE THEN GOSUB MAIN.PARA

PROGRAM.EXIT:
*
      RETURN
*
INITIALISE:
*
*GB0101324 S
* EN_10001726 S/E - Moved the code of doing OPF for
* LIMIT.CHANGE.HIST file to JLMT.REP.LIAB.MOVE.LOAD
*GB0101324 E

      READ YR.LIMIT.CHANGE FROM F.LIMIT.CHANGE, "SYSTEM" ELSE YR.LIMIT.CHANGE = ''
*
      RETURN
*
MAIN.PARA:
*
*------------------------------------------------------------------------
* EN_10001726 S
      CALL LIMIT.REP.LIAB.MOVE.ONLINE    ; * New program which
* does all the processing except reporting.
*
* EN_10001726 E
*
      RETURN                             ; * end of pgm
*
*************************************************************************
*
*************************************************************************

   END
