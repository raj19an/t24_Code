*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE IFRS.AMENDMENT.PROCESS.COB(RECORD.ID)

* Routine to do the catch up process if in any case the
* IFRS.AMENDMENT.SERVICE fails to do so.

    $INSERT I_COMMON
    $INSERT I_EQUATE

    CALL IFRS.AMENDMENT.PROCESSING(RECORD.ID)

    RETURN
