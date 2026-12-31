*-----------------------------------------------------------------------------
* <Rating>-2</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE E.AA.SOURCE.BAL
*
** Enquiry routine to build stmt entry format record to display the accounting
** schema for a product.
** The routine will build R.RECORD in the format of a STMT entry. THis has been
** constructed by the routine AA.BUILD.ACCOUNTING.SCHEMA using the soft accounting
** tables
*
*-----------------------------------------------------------------------------
*** <region name= Modification History>
*** <desc> </desc>
*
* 28/10/09 - EN_10004405
*            Ref : SAR-2008-11-06-0009
*            Deposits Infrastructure - Review Activities and Actions
*
*** </region>
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_ENQUIRY.COMMON
    $INSERT I_AA.APP.COMMON
    $INSERT I_F.AA.PRODUCT.DESIGNER
    $INSERT I_F.AA.ARRANGEMENT
    $INSERT I_F.AA.SOURCE.CALC.TYPE
*
*
** Id is an index number
** Details of the activity, property, action and rule id used are in
** AA.ITEM.REF field
*
    ARR.ID = O.DATA['*',1,1]
    PROPERTY = O.DATA['*',2,1]
    EFF.DATE = TODAY
    STAGE = AA$PUBLISH
    ARR.REC = ''
    R.SOURCE.CALC.TYPE = ''
    RET.ERR = ''
*
    O.DATA = ''
    CALL AA.GET.ARRANGEMENT.PRODUCT(ARR.ID, EFF.DATE, ARR.REC,PRODUCT.ID,'')
    IF ARR.REC<AA.ARR.START.DATE> GT EFF.DATE THEN          ;*Take this date - for future dated arrangement and get the product
        EFF.DATE = ARR.REC<AA.ARR.START.DATE>
        CALL AA.GET.ARRANGEMENT.PRODUCT(ARR.ID, EFF.DATE, ARR.REC,PRODUCT.ID,'')
    END

    CALL AA.GET.PRODUCT.PROPERTY.RECORD("PRODUCT", STAGE, PRODUCT.ID, '', '', '', '', EFF.DATE, R.PRODUCT, READ.ERROR)


    LOCATE PROPERTY IN R.PRODUCT<AA.PRD.CALC.PROPERTY,1> SETTING PROP.POS THEN

        SOURCE.CALC.ID = R.PRODUCT<AA.PRD.SOURCE.TYPE,PROP.POS>       ;* Pick the source calc id if found

        CALL CACHE.READ('F.AA.SOURCE.CALC.TYPE', SOURCE.CALC.ID, R.SOURCE.CALC.TYPE, RET.ERROR)

        IF R.SOURCE.CALC.TYPE<AA.SRC.SOURCE.TYPE> EQ "BALANCE" THEN
            O.DATA = R.SOURCE.CALC.TYPE<AA.SRC.CALC.TYPE>
        END

    END
*
    RETURN
END

