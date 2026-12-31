* Version 2 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE MI.EOD.BUILD.PL(CONTRACT.ID)
*************************************************************************
* Routine to run the building of MI.AUTO.ENTRY records, as set on the
* application MI.AUTO.GEN. Records on the MI.AUTO.GEN file are
* set on the batch job MI.EOD.AUTO.GEN and each one is run in turn
*
* 01/10/02 - EN_10001357
*            Multithreaded Job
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
$INSERT I_EQUATE
$INSERT I_COMMON
$INSERT I_F.BATCH
$INSERT I_MI.EOD.BUILD.PL.COMMON
*************************************************************************
* Load R.NEW with the MI.AUTO.GEN record
*
      MI.AUTO.GEN.ID = CONTRACT.ID
      CALL F.MATREAD(FN.MI.AUTO.GEN, MI.AUTO.GEN.ID, MAT R.NEW, 500, F.MI.AUTO.GEN, '')
      CALL MI.AUTO.GEN.RUN
*
      RETURN
   END
