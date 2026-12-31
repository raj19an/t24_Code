*-----------------------------------------------------------------------------
* <Rating>-80</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.GC.CHECK.CONS.FOR.APP(REF.APPLICATION, REF.ID, REF.RECORD, RESVD01, RESVD02, RESULT, NARRATIVE, CONS.POS, CONS.ID, RESVD03, RESVD04)
*-----------------------------------------------------------------------------
!** Simple SUBROUTINE template
* @author aleggett@temenos.com
* @stereotype subroutine
* @package infra.eb
*!
*-----------------------------------------------------------------------------
* Check Generic Global Constraints API
*-----------------------------------------------------------------------------
*-----------------------------------------------------------------------------
* Modification Details:
*-----------------------------------------------------------------------------
*
* 22/07/08 - EN_10003765 - aleggett@temenos.com
*            Created as part of SAR-2008-01-10-0001
*            Extend Generic Global Constraints processing to check constraints
*            for type 'L' applications via API.
*
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_EB.GC.COMMON
*-----------------------------------------------------------------------------
      GOSUB initialise
      GOSUB initialiseCommonBlock
      GOSUB saveCurrentCommonVariables
      GOSUB checkConstraints
      GOSUB processResults
      GOSUB restoreCurrentCommonVariables
      GOSUB clearCommonBlock
      
      RETURN
*-----------------------------------------------------------------------------
initialise:

* Initialise parameters passed out and internal variables

      DIM SAVE.R.NEW(C$SYSDIM)

      RESVD01 = ''
      RESVD02 = ''
      RESVD03 = ''
      RESVD04 = ''
      RESULT = ''
      NARRATIVE = ''
      CONS.POS = ''
      CONS.ID = ''
      
      RETURN

*-----------------------------------------------------------------------------
initialiseCommonBlock:

* Initialise common block variables that will be populated by Constraint processing

      EB$GC.FUNCTION.CALL = @TRUE
      EB$GC.RESULT = ''
      EB$GC.NARRATIVE = ''
      EB$GC.CONS.POS = ''
      EB$GC.CONS.ID = ''

      RETURN

*-----------------------------------------------------------------------------
saveCurrentCommonVariables:

* save the current systemwide common variables that could be changed by
* constraints processing



      SAVE.APPLICATION = APPLICATION
      SAVE.ID.NEW = ID.NEW
      MAT SAVE.R.NEW = MAT R.NEW
      SAVE.AF = AF
      SAVE.AV = AV
      SAVE.AS = AS

      RETURN

*-----------------------------------------------------------------------------
checkConstraints:

* Call the standard constraints functionality with the required data

      APPLICATION = REF.APPLICATION
      ID.NEW = REF.ID
      MATPARSE R.NEW FROM REF.RECORD
      
      CALL EB.GC.CHECK.CONSTRAINT

      RETURN
      
*-----------------------------------------------------------------------------
processResults:

* Process any constraints errors passed back.

      IF EB$GC.RESULT NE '' THEN
         RESULT = EB$GC.RESULT
         NARRATIVE = EB$GC.NARRATIVE
         CONS.POS = EB$GC.CONS.POS
         CONS.ID = EB$GC.CONS.ID
      END

      RETURN
      
*-----------------------------------------------------------------------------
restoreCurrentCommonVariables:

* restore the current systemwide common variables that could have been changed
* by constraints processing

      APPLICATION = SAVE.APPLICATION
      ID.NEW = SAVE.ID.NEW
      MAT R.NEW = MAT SAVE.R.NEW
      AF = SAVE.AF
      AV = SAVE.AV
      AS = SAVE.AS

      RETURN

*-----------------------------------------------------------------------------
clearCommonBlock:

* clear common block variables so that standard constraint processing will
* not be affected by these.

      EB$GC.FUNCTION.CALL = @FALSE
      EB$GC.RESULT = ''
      EB$GC.NARRATIVE = ''
      EB$GC.CONS.POS = ''
      EB$GC.CONS.ID = ''

      RETURN

*-----------------------------------------------------------------------------
END
