*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EB.COMM.ACCRUAL.SC(EB.ACCRUAL.ID)
*-------------------------------------------------------------------------
* This job is intended to run the accrual processing of the safekeeping
* and advisory fees.
* It will not use any code itself but just pass through to the core routines
* to do the same. The work will be done in the filter routine to ensure the
* two jobs do not try and accrue the same fees.
*-------------------------------------------------------------------------
* Modification History:
*
* 29/10/09 - 6828 - dgearing@temenos.com
*            Problems with sc safekeeping and advisory fee accrual & capitalisation &
*            valuations. The valuation ran in sc.sys.end.of.day but accrual/capitalisation
*            ran in system.end.of.day5 which meant the valuation didn't show the charges.
*            So the sc fee accrual, realisation are split out from the general fee
*            accrual into a new job. Both accrual jobs now have a filter routine so that
*            the system does not try and accrue the same fee twice.
*--------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE

    CALL EB.COMM.ACCRUAL(EB.ACCRUAL.ID)

    RETURN

    END

