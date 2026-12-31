* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-10</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.CRYS.PERF.CALC.CS

$INSERT I_EQUATE
$INSERT I_COMMON
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.SEC.ACC.MASTER
$INSERT I_F.DATES
*
      BEGIN CASE
         CASE O.DATA[1,5] = 'CPERF'
            YREP.MONTH = O.DATA[6,2]
            YREP.MONTH = FMT(YREP.MONTH,'2"0"R')
            GOSUB CALC.PERF
         CASE O.DATA = 'CMONTH'
            O.DATA = R.RECORD<SC.SAM.INVESTED.CAPL,1>
            CONVERT @SM TO @VM IN O.DATA
         CASE O.DATA = 'CCONTR'
            O.DATA = R.RECORD<SC.SAM.INVESTED.CAPL,2>
            CONVERT @SM TO @VM IN O.DATA
         CASE O.DATA = 'CWITH'
            O.DATA = R.RECORD<SC.SAM.INVESTED.CAPL,3>
            CONVERT @SM TO @VM IN O.DATA
      END CASE
      RETURN

**********
CALC.PERF:
**********
      R.RECORD<SC.SAM.INVESTED.CAPL> = ''
      YWITHDX = ''
      YCONTRX = ''
      YMARKX = ''

      YTOD = R.DATES(EB.DAT.TODAY)
      YCURRENT.MONTH = YTOD[5,2]

      YMAX.PERF = DCOUNT(R.RECORD<SC.SAM.PERFORM.DATE>,@VM)
      FOR YK = YMAX.PERF TO 1 STEP -1

         BEGIN CASE
            CASE YK = 1 AND YMARKX
               R.RECORD<SC.SAM.INVESTED.CAPL,1,1> = 99
               R.RECORD<SC.SAM.INVESTED.CAPL,2,1> = YCONTRX - R.RECORD<SC.SAM.CONTRIBUTIONS,1>
               R.RECORD<SC.SAM.INVESTED.CAPL,3,1> = YWITHDX - R.RECORD<SC.SAM.WITHDRAWALS,1>

            CASE YK = 1 AND NOT(YMARKX)
               R.RECORD<SC.SAM.INVESTED.CAPL,1,1> = 99
               R.RECORD<SC.SAM.INVESTED.CAPL,2,1> = 0
               R.RECORD<SC.SAM.INVESTED.CAPL,3,1> = 0

            CASE R.RECORD<SC.SAM.PERFORM.DATE,YK>[5,2] LE YREP.MONTH AND YMARKX
               PERF.MONTH += 1
               R.RECORD<SC.SAM.INVESTED.CAPL,1,YK> = PERF.MONTH
               R.RECORD<SC.SAM.INVESTED.CAPL,2,YK> = YCONTRX - R.RECORD<SC.SAM.CONTRIBUTIONS,YK>
               R.RECORD<SC.SAM.INVESTED.CAPL,3,YK> = YWITHDX - R.RECORD<SC.SAM.WITHDRAWALS,YK>

            CASE R.RECORD<SC.SAM.PERFORM.DATE,YK>[5,2] GT YREP.MONTH
               R.RECORD<SC.SAM.INVESTED.CAPL,1,YK> = -1
               R.RECORD<SC.SAM.INVESTED.CAPL,2,YK> = 0
               R.RECORD<SC.SAM.INVESTED.CAPL,3,YK> = 0

            CASE R.RECORD<SC.SAM.PERFORM.DATE,YK>[5,2] EQ YREP.MONTH AND NOT(YMARKX)
               PERF.MONTH = 0
               R.RECORD<SC.SAM.INVESTED.CAPL,1,YK> = 0
               R.RECORD<SC.SAM.INVESTED.CAPL,2,YK> = 0
               R.RECORD<SC.SAM.INVESTED.CAPL,3,YK> = 0
               YWITHDX = R.RECORD<SC.SAM.WITHDRAWALS,YK>
               YCONTRX = R.RECORD<SC.SAM.CONTRIBUTIONS,YK>
               YMARKX = YK

         END CASE

      NEXT YK

      RETURN

*********
   END
