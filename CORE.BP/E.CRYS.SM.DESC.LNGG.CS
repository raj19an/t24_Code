* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>300</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.CRYS.SM.DESC.LNGG.CS

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_F.SC.CASH.FLOW
    $INSERT I_CustomerService_Language

    IF R.RECORD<SC.CAF.APPLICATION,VC> # 'SC' THEN RETURN

    customerKey = ID['-',1,1]
    customerLanguage = ''
    CALL CustomerService.getLanguage(customerKey,customerLanguage)
    YLANG = customerLanguage<Language.language>

    IF NOT(YLANG) THEN YLANG = '1'

    NOLNGG = DCOUNT(O.DATA<1,1>,SM)
    IF NOLNGG = '1' THEN YLANG = '1'

    YDESC = ''
    NOLINE = DCOUNT(O.DATA,VM)
    FOR I = 1 TO NOLINE
        YDESC<1,I> = O.DATA<1,I,YLANG>
    NEXT I
    CONVERT @VM TO "@" IN YDESC
    O.DATA = YDESC

    RETURN
    END
