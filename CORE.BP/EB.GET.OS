* Version n dd/mm/yy  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-35</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.GET.OS(RETURN.OS)
*------------------------------------------------------------------------
*
*------------------------------------------------------------------------
* Modification History :
*------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
*------------------------------------------------------------------------

      GOSUB INITIALISE
      IF RUNNING.IN.JBASE THEN
         GOSUB GET.JBASE.OS
      END ELSE
         GOSUB GET.UNIVERSE.OS
      END

      RETURN

*
*------------------------------------------------------------------------
*
GET.JBASE.OS:
*
* The jBASE command returns UNIX, WINNT or WIN95
* Others maybe added later (0S390, 0S400, etc.)
* but for now we assume that if it is not UNIX then
* it must be NT
*
      RETURN.OS = SYSTEM(1017)
      IF RETURN.OS <> 'UNIX' THEN
         RETURN.OS = 'NT'
      END
      RETURN
*
GET.UNIVERSE.OS:
*
* SYSTEM(91) returns 0 for UNIX and 1 for NT (Universe)
*
      IF SYSTEM(91) = 0 THEN
         RETURN.OS = 'UNIX'
      END ELSE
         RETURN.OS = 'NT'
      END
      RETURN

INITIALISE:
      RETURN.OS = ''

      RETURN

*
*------------------------------------------------------------------------
*
   END
