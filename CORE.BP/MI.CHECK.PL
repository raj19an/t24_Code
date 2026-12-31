*-----------------------------------------------------------------------------
* <Rating>-30</Rating>
*-----------------------------------------------------------------------------
* Version 5 02/06/00  GLOBUS Release No. 200508 30/06/05
*************************************************************************
***
*** MI.CHECK.PL - This routines checks to ensure that the Profit and Loss
***               allocation is up to date.
***             - Sets the variable PROCEED to null if this is not the
***               case.
***             - Sets the variable PROCEED to 'Y' if the P and L
***               allocation is up to date and the build of the MI
***               databases is ok to run.
***             - Routine called from MI.BUILD.DATABASE.RUN
***
*************************************************************************
*
* 05/11/96 - GB9601524
*            Changes made to use MI.DATES instead of BAL.MVMT.PARAMS
*
* 01/04/97 - GB9700361
*            Check the file is up to date regarding the REBUILD.TO.DATE, if set.
*
* 20/02/03 - GLOBUS_BG_100003483
*            Converted '$' to '_' in routine name.
*
* 04/06/03 - GLOBUS_BG_100004358
*            Conversion "$" & "_"  to "."  in routine name.
*            (overwrite/ignore the previous conversion of  "$" to "_").
*            This is to ensure that routines will compile and work in
*            jBASE 4.1 and on non ASCII platforms.
*
*************************************************************************
      SUBROUTINE MI.CHECK.PL(PROCEED)
*************************************************************************

$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.MI.DATES
$INSERT I_F.MI.BUILD.DATABASE

      GOSUB INITIALISE

      IF REBUILD.FLAG = 'N' THEN         ; * Don't care about P & L being up to date.
         PROCEED = 'Y'
      END ELSE
*
* If we care about P & L and a date is set just run it.
*
         IF REBUILD THEN
            CALL EOD.MI.PL.ALLOCATE(REBUILD)
            PROCEED = 'Y'
         END ELSE
*
* Otherwise check with user before running the build
*
            GOSUB CHECK.DATE
         END
      END
*
      RETURN

*************************************************************************
*** SUBROUTINES
*************************************************************************

CHECK.DATE:
*
* If the last run date is set to yesterday then don't build
* as it is already up to date.
*
      IF LAST.RUN = YESTERDAY THEN
         PROCEED = 'Y'
      END
*
* If the last run date is the same as or after the rebuild to date
* then thats okay too.
*
      IF LAST.RUN >= REBUILD.TO THEN
         PROCEED = 'Y'
      END
*
      IF NOT(PROCEED) THEN
         TEXT = 'P & L ALLOCATION NOT UP TO DATE. BUILD?'
         CALL OVE
         IF TEXT = 'Y' THEN
            CALL EOD.MI.PL.ALLOCATE('')  ; * Brings it fully up to date
            PROCEED = 'Y'
         END
      END

      RETURN

INITIALISE:

      PROCEED = ''
*** Open the files here

      FN.MI.DATES = 'F.MI.DATES'
      F.MI.DATES = ''
      CALL OPF(FN.MI.DATES,F.MI.DATES)

*** Read the parameter record

      CALL F.READ(FN.MI.DATES, ID.COMPANY, PARAM.REC, F.MI.DATES, READ.ERR)

*** And set the last run date

      LAST.RUN = PARAM.REC<MI.DAT.PL.ALLOCATE>

      YESTERDAY = TODAY

      CALL CDT('',YESTERDAY,'-1C')

      REBUILD = R.NEW(MI.BUILD.REBUILD.PL.ALLOC)
      REBUILD.FLAG = R.NEW(MI.BUILD.PL.ALLOC.REQD)
      REBUILD.TO = R.NEW(MI.BUILD.REBUILD.TO.DATE)

      RETURN

   END
