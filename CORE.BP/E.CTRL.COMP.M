* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>190</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE E.CTRL.COMP.M(ENQUIRY.DATA)
!----------------------------------------------------------------------!
!                                                                      !
!----------------------------------------------------------------------!

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.AM.COMPOSITE
$INSERT I_ENQUIRY.COMMON
$INSERT I_F.ENQUIRY.SELECT

*----------
INITIALISE:
*----------

      F.AM.COMPOSITE = ''
      AM.COMPOSITE.FILE = 'F.AM.COMPOSITE'
      CALL OPF(AM.COMPOSITE.FILE,F.AM.COMPOSITE)
*
      ENQ.DATA = ENQUIRY.DATA

      LOCATE "COMP.NO" IN ENQ.DATA<2,1> SETTING POS ELSE POS = ''
      IF POS THEN COMP.NO = ENQ.DATA<4,POS>

      READV AM.COMP.REC FROM F.AM.COMPOSITE, COMP.NO, 0 ELSE
         ENQ.ERROR = 'INVALID COMPOSITE NUMBER ':COMP.NO
      END

      RETURN

   END
