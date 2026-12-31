* Version 3 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>180</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE LEVEL.UP.EX
REM "LEVEL.UP.EX",840424-001
*
$INSERT I_COMMON
$INSERT I_EQUATE
*
*************************************************************************
*
* Reload old pgm. figures (LEVEL before '!'-Function)
*
      F.APPLIC.LEVEL = ""
      CALL OPF ("F.APPLIC.LEVEL2", F.APPLIC.LEVEL)
      KEY.START = TNO:"$":LEVEL.NO:"000000"
*
      READ T.RETURN.DATA FROM F.APPLIC.LEVEL, KEY.START:"$T.RETURN.DATA"
         ELSE T.RETURN.DATA = ""
      IF T.RETURN.DATA<3> <> "" THEN
         X = INDEX("ACDEHILPRSV",T.RETURN.DATA<3>,1)
         IF X > 0 THEN T.RETURN.DATA<3> = T.REMTEXT(X+24)[1,1]
      END
*
      INPUT.BUFFER = INPUT.BUFFER:" ":T.RETURN.DATA<1>:" ":T.RETURN.DATA<2>:" ":T.RETURN.DATA<3>:" ":T.RETURN.DATA<4>
      INPUT.BUFFER = TRIM(INPUT.BUFFER:" ":T.RETURN.DATA<7>)
*
      LEVEL.NO = LEVEL.NO - 1 ; L1ST = L1ST - 4 ; LEVEL.STATUS = "UP"
      RETURN
*
*************************************************************************
   END
