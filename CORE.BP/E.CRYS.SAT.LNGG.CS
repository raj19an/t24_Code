* Version n dd/mm/yy  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.CRYS.SAT.LNGG.CS

    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_CustomerService_Language

    customerKey = ID['-',1,1]
    customerLanguage = ''
    CALL CustomerService.getLanguage(customerKey,customerLanguage)
    YLANG = customerLanguage<Language.language>

    IF NOT(YLANG) THEN
        YLANG = '1'
    END

    IF O.DATA<1,YLANG> THEN
        O.DATA = O.DATA<1,YLANG>
    END ELSE
        O.DATA = O.DATA<1,1>
    END
    RETURN

    END
