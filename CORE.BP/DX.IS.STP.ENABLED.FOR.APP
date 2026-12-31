* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-10</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DX.IS.STP.ENABLED.FOR.APP(APPLICATION.NAME, IS.STP.ENABLED)
*-----------------------------------------------------------------------------
* Program Description
* Determines if Straight throught processing is enabled for the
* APPLICATION.NAME that has been passed in.
* STP status for the application is returned in IS.STP.ENABLED.
*-----------------------------------------------------------------------------
* Modification History :
* 11/03/07 - EN_10003257
*            Created
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.DX.PARAMETER
*-----------------------------------------------------------------------------

      GOSUB INITIALISE

      IF DX.PAR.ERR THEN
         E = DX.PAR.ERR
      END ELSE
         STP.IS.ENABLED = R.DX.PARAMETER<DX.PAR.STP.ENABLED> EQ 'YES'
         STP.ENABLED.APPS = RAISE(R.DX.PARAMETER<DX.PAR.STP.ENABLED.APPS>)
         IF STP.IS.ENABLED AND APPLICATION.NAME NE '' THEN
            LOCATE APPLICATION.NAME IN STP.ENABLED.APPS SETTING POS THEN
               IS.STP.ENABLED = @TRUE
            END
         END
      END

      RETURN

*-----------------------------------------------------------------------------
INITIALISE:
      IS.STP.ENABLED = @FALSE

      FN.DX.PARAMETER = 'F.DX.PARAMETER'
      F.DX.PARAMETER  = ''
      DX.PAR.ERR = ''
      CALL EB.READ.PARAMETER(FN.DX.PARAMETER,'N','',R.DX.PARAMETER,'SYSTEM',F.DX.PARAMETER,DX.PAR.ERR)

      RETURN

*-----------------------------------------------------------------------------
*
   END
