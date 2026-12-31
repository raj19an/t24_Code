* Version n dd/mm/yy  GLOBUS Release No. G12.1.00 30/10/01
*-----------------------------------------------------------------------------
* <Rating>-14</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.GET.SC.VEH.VB(ENQUIRY.DATA)

**********************************************************************
*
* Enquiry routine to get the correct SC.VEH.YYYYMM file based on the
* user input.
*
*  Author  : CMS
*  Date    : 14-08-2001
*
**********************************************************************
*  Modifications
*  05-Feb-2003 : GLOBUS_CI_10007195
*                Improve performance using concat file
*
* 28/05/04 - EN_10002270
*            This routine has been changed as a part back value file optimisation enhancement
*            Apart from the file access changes ( SC.VEH.YYYYMM to AM.VEH.MM)
*            there are no changes to existing functionality
*
* 23/09/08 - EN_10003824
*            Historical Valuation
*---------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.ENQUIRY.SELECT
$INSERT I_F.ENQUIRY
$INSERT I_F.COMPANY
$INSERT I_F.FILE.CONTROL


      SEC.NO = ''                                         ; * EN_10003824 - S
      V.DATE = ''

      LOCATE 'SECURITY.NO' IN ENQUIRY.DATA<2,1> SETTING SEC.POS THEN
         SEC.NO = ENQUIRY.DATA<4,SEC.POS>
         ENQ.CRIT = ENQUIRY.DATA<3,SEC.POS>    ; * CI_10007195
      END
      LOCATE 'VAL.DATE' IN ENQUIRY.DATA<2,1> SETTING V.POS THEN
         V.DATE = ENQUIRY.DATA<4,V.POS>
      END
      IF V.DATE = 'CANCEL' OR V.DATE EQ C.U THEN
          RETURN
      END

      IF V.DATE[5,2] LE 0 OR V.DATE[5,2] GT 12 THEN
         TEXT = 'INVALID MONTH'
         CALL REM
         RETURN
      END

      FN.AM.VEH = 'F.AM.VEH'
      F.AM.VEH = ''
      CALL AM.OPEN.VEH(FN.AM.VEH, V.DATE[1,6], F.AM.VEH, '')

      container = FIELD(FN.AM.VEH, '.', 4)

      IF F.AM.VEH EQ '' THEN
          ENQ.ERROR = "FILE.CONTROL entry, not found ":DATA.FILE.NAME
          RETURN
      END

      IF V.DATE AND SEC.NO THEN
         SEL.VAL = SEC.NO:'...':V.DATE:'...'
             ENQUIRY.DATA<2> = ''
             ENQUIRY.DATA<3> = ''
             ENQUIRY.DATA<4> = ''
             ENQUIRY.DATA<2,1> = '@ID'
             ENQUIRY.DATA<3,1> = 'LK'
             ENQUIRY.DATA<4,1> = SEL.VAL
      END ELSE
         TEXT = 'INVALID ENQUIRY SELECTION'
         CALL REM
         RETURN
      END

      ENQ.ID = ENQUIRY.DATA<1>
      R.ENQ<ENQ.FILE.NAME> = "AM.VEH":".":container   ; * EN_10003824 - E
      WRITE R.ENQ TO F.ENQ , ENQ.ID
      FL = R.ENQ<ENQ.FILE.NAME>

*CI_10007195 -s
* If Portfolio id is given and operand matches 'eq' or 'lk' then
* build the id.list

      IF ENQ.CRIT MATCHES 'EQ':VM:'LK' THEN
          FN.VEH.CON = 'F.SC.VEH.PORT.DATE.CON'
          FV.VEH.CON = ''
          CALL OPF(FN.VEH.CON, FV.VEH.CON)
          CALL F.READ(FN.VEH.CON, SEC.NO:".":V.DATE, CONCAT.REC, FV.VEH.CON, RET.CODE)
          FORMLIST CONCAT.REC
      END
*CI_10007195 -e
      RETURN

   END
