* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>260</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE AM.EXP.CALC.FX(SC.VAL.ID,R.SC.VAL,R.AM.EXPOSURE)


!-----------------------------------------------------------------------!
!                                                                       !
!         Date of Written : 04/05/03                                    !
!         Author          : AM - Team, Chennai                          !
!         Release         : G14.0.00                                    !
!                                                                       !
! Routine which returns  Economic exposure for forex instuments         !
!                                                                       !
!                                                                       !
! Parameters :-                                                         !
!                                                                       !
! 1. SC.VAL.ID [in]  - ID of SC.VALUATION.EXTRACT          !
! 2. R.SC.VAL [in]  - Record of SC.VALUATION.EXTRACT      !
! 3. R.AM.EXPOSURE [out]      - Array in I_AM.EXPOSURE format           !
!                                                                       !
! Modifications :-                                                      !
! ________________                                                      !
! dd/mm/yy - Comment                                                    !
!-----------------------------------------------------------------------!


* 19/06/2003 - BG_100004535
*  The control is returned if reference ccy of
*  portfolio and security ccy are same.
*
* 15/07/03 - BG_100004759
*  An unnecessary statment is removed
*
* 21 SEP 03 - BG_100005660
*               Exposure ccy is always refference ccy of portfolio.

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.SC.VALUATION.EXTRACT
$INSERT I_AM.EXPOSURE
$INSERT I_F.FOREX
$INSERT I_F.SEC.ACC.MASTER


      INSTRUMENT.CODE = R.SC.VAL<SC.VEX.SECURITY.NO>
      PORT.ID = FIELD(SC.VAL.ID,'.',1)
      CALL DBR('SEC.ACC.MASTER':FM:SC.SAM.REFERENCE.CURRENCY,PORT.ID,REF.CCY)
      IF R.SC.VAL<SC.VEX.SECURITY.CCY> EQ REF.CCY THEN RETURN          ; * BG_100004535
      B.OR.S = FIELD(SC.VAL.ID,'.',2)
      B.OR.S = B.OR.S[1]


      XCHANGE = R.SC.VAL<SC.VEX.COST.PRICE>
      AMT1 = -R.SC.VAL<SC.VEX.NO.NOMINAL>
      GOSUB EXCHRATE
      EXPOSURE.AMT = AMT2
      EXPOSURE.CCY = CCY2                ; * BG_100005660
      XOPTION = 'LEAD'
      GOSUB UPDATE.ARRAY

      XCHANGE = R.SC.VAL<SC.VEX.MARKET.PRICE>
      AMT1 = R.SC.VAL<SC.VEX.NO.NOMINAL>
      GOSUB EXCHRATE
      EXPOSURE.AMT = AMT2
      EXPOSURE.CCY = CCY2                ; * BG_100005660
      IF B.OR.S EQ 'B' THEN XOPTION = 'BUY' ELSE XOPTION = 'SELL'
      GOSUB UPDATE.ARRAY



      RETURN


*~~~~~~~~~~~~~~~~~~~~~~~~~~~~
UPDATE.ARRAY:
*~~~~~~~~~~~~~~~~~~~~~~~~~~~~


      IF R.AM.EXPOSURE THEN
         R.AM.EXPOSURE<AM.EXP.SAM.CODE> := VM:PORT.ID
         R.AM.EXPOSURE<AM.EXP.TYPE> := VM:"EXPOSURE"
         R.AM.EXPOSURE<AM.EXP.APPLICATION> := VM:'FX'
         R.AM.EXPOSURE<AM.EXP.OPTION> := VM:XOPTION
         R.AM.EXPOSURE<AM.EXP.CODE> := VM:INSTRUMENT.CODE
         R.AM.EXPOSURE<AM.EXP.VALUATION> := VM:EXPOSURE.AMT
         R.AM.EXPOSURE<AM.EXP.CURRENCY> := VM:EXPOSURE.CCY
         R.AM.EXPOSURE<AM.EXP.SC.VAL.KEY> := VM:SC.VAL.ID
      END
      ELSE
         R.AM.EXPOSURE<AM.EXP.SAM.CODE> = PORT.ID
         R.AM.EXPOSURE<AM.EXP.TYPE> = "EXPOSURE"
         R.AM.EXPOSURE<AM.EXP.APPLICATION> = 'FX'
         R.AM.EXPOSURE<AM.EXP.OPTION> = XOPTION
         R.AM.EXPOSURE<AM.EXP.CODE> = INSTRUMENT.CODE
         R.AM.EXPOSURE<AM.EXP.VALUATION> = EXPOSURE.AMT
         R.AM.EXPOSURE<AM.EXP.CURRENCY> = EXPOSURE.CCY
         R.AM.EXPOSURE<AM.EXP.SC.VAL.KEY> = SC.VAL.ID
      END
      RETURN

*****************
EXCHRATE:
*****************


      AMT2 = ''
      CCY1 = R.SC.VAL<SC.VEX.SECURITY.CCY>
      CCY2 = REF.CCY
      CALL EXCHRATE('1',CCY1,AMT1,CCY2,AMT2,'',XCHANGE,'','','')
      RETURN


   END
