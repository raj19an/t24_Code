*-----------------------------------------------------------------------------
* <Rating>-16</Rating>
*-----------------------------------------------------------------------------
* Version 1 31/07/02  GLOBUS Release No. 200508 30/06/05

      SUBROUTINE E.AM.GROUP.ROLL.D(OUT.ARRAY)
************************************************************************
*
* EN_10000955 - 31/07/02
*
* Author       - AM.TEAM
*
* Location     - Asset Management Team, Chennai.
*
* Nofile Enquiry Routine attached to the Enquiry AM.GROUP.ROLLING.D
*
* Routine that list the portfolio ids that are linked to group in the
* file AM.GROUP.PORT.
*
* 17/10/2002 - BG_100002385
*              Removed unwanted coding lines.
*              Display error message if record not found.
*              Changed the process flow.
*              New fields are added to the enquiry to display the details
*              of the portfolios linked to the group.
*
*************************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.GROUP.PORT
$INSERT I_F.AM.PERF.DETAIL.GRP
$INSERT I_ENQUIRY.COMMON
* BG_100002385 - Start/End
$INSERT I_F.SEC.ACC.MASTER
*************************************************************************
*-------------
* MAIN.PROCESS
*-------------

      GROUP.ID = ''
* BG_100002385 - Start
      START.DATE = TODAY
      R.AGPCH = ''
* BG_100002385 - End

      LOCATE 'GROUP.ID' IN D.FIELDS<1> SETTING POS THEN
         GROUP.ID = D.RANGE.AND.VALUE<POS>
      END

      LOCATE 'START.DATE' IN D.FIELDS<1> SETTING POS THEN
         START.DATE = D.RANGE.AND.VALUE<POS>
      END

      FN.AGPCH = 'F.AM.GROUP.PORT.CONCAT.HIST'
      FP.AGPCH = ''
      CALL OPF(FN.AGPCH,FP.AGPCH)

      FN.AGPC = 'F.AM.GROUP.PORT.CONCAT'
      FP.AGPC = ''
      CALL OPF(FN.AGPC,FP.AGPC)

* BG_100002385 - Start
      FN.SAM = 'F.SEC.ACC.MASTER'
      FP.SAM = ''
      CALL OPF(FN.SAM,FP.SAM)

      IF START.DATE EQ TODAY THEN
         ID.AGPCH = GROUP.ID
         CALL F.READ(FN.AGPC,ID.AGPCH,R.AGPCH,FP.AGPC,ER)
      END ELSE
         ID.AGPCH = GROUP.ID:'-':START.DATE
         CALL F.READ(FN.AGPCH,ID.AGPCH,R.AGPCH,FP.AGPCH,ER)
         IF ER THEN
            R.AGPCH = "No records to display on the selected date."
         END
      END
* BG_100002385 - End

      NO.OF.PORT = DCOUNT(R.AGPCH,FM)
      FOR I = 1 TO NO.OF.PORT

* BG_100002385 - Start
         CALL F.READ(FN.SAM,R.AGPCH<I>,R.SAM,FP.SAM,ERR)
         IF ERR THEN
            ACC.NAM = ERR:' IN "SEC.ACC.MASTER".'
         END ELSE
            REF.CCY = R.SAM<SC.SAM.REFERENCE.CURRENCY>
            VAL.CCY = R.SAM<SC.SAM.VALUATION.CURRENCY>
            ACC.OFF = R.SAM<SC.SAM.ACCOUNT.OFFICER>
            ACC.NAM = R.SAM<SC.SAM.ACCOUNT.NAME>
         END

         OUT.ARRAY<-1> = GROUP.ID:'*':START.DATE:'*':R.AGPCH<I>:'*':REF.CCY:'*':VAL.CCY:'*':ACC.OFF:'*':ACC.NAM
* BG_100002385 - End

      NEXT I

      RETURN
   END
