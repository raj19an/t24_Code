*-----------------------------------------------------------------------------
* <Rating>175</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE DAS.RE.STAT.LINE.BAL(THE.LIST, THE.ARGS, TABLE.SUFFIX)
*-----------------------------------------------------------------------------
* Data Access Servive for RE.STAT.LINE.BAL
* Implements the query definition for all queries that can be used against
* the RE.STAT.LINE.BAL table.
* The method signature must remain:
* THE.LIST, THE.ARGS, TABLE.SUFFIX
* where
* THE.LIST     - Passes in the name of the query and is held in MY.CMD. Returns the ley list.
* THE.ARGS     - Variable parts of selection data, normally field delimited.
* TABLE.SUFFIX - $NAU, $HIS or blank. Used to access non-live tables.
*-----------------------------------------------------------------------------
* Modification History:
*
* 01/03/07 - BG_100013185
*            Creation.
* 09/03/07 - EN_10003256
*            Added dasReStatLineBalForReJournalWork
*            Added dasReStatLineBalBuildClosingBalanceByReportline
*
* 19/10/08 - BG_100020360
*            Modified dasReStatLineBalForEBuildPlReportWork
*            Added dasReStatLineBalForeEqPeriodEndPlReportWork
*
* 01/03/2010 - DEFECT 24764 / TASK 25641
*              Performance problem in the job
*              Select line cont by company id for multibook setup alone.
*
* 25/03/10 - Defect-20041 / Task-33932
*            Added dasReStatLineBalEnqSel
*
*-----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.RE.STAT.LINE.BAL
    $INSERT I_DAS.RE.STAT.LINE.BAL.NOTES
    $INSERT I_DAS
*-----------------------------------------------------------------------------
*** <region name= BUILD.DATA>
BUILD.DATA:
***

    BEGIN CASE
        CASE MY.CMD = dasAllIds ; * Standard to return all keys

        CASE MY.CMD = dasReStatLineBalIdLike ; * Id like specified
            MY.FIELDS = '@ID'
            MY.OPERANDS = 'LK'
            MY.DATA = dasWildcard : THE.ARGS<1> : dasWildcard

        CASE MY.CMD = dasReStatLineBalForReJournalWork
            * E.BUILD.JOURNAL.LIST
            MY.FIELDS<1>   = 'REPORT.NAME'
            MY.OPERANDS<1> = 'EQ'
            MY.DATA<1>     = THE.ARGS<1>
            MY.JOINS<1>    = 'AND'
            *
            MY.FIELDS<2>   = '@ID'
            MY.OPERANDS<2> = 'LK'
            MY.DATA<2>     = dasWildcard : THE.ARGS<2>
            MY.JOINS<2>    = 'AND'
            MY.OPTIONAL.FIELDS<2> = dasIsAnOptionalField
            *
            MY.FIELDS<3>   = 'PERIOD.END.DATE'
            MY.OPERANDS<3> = 'GE'
            MY.DATA<3>     = THE.ARGS<3>
            MY.JOINS<3>    = 'AND'
            MY.OPTIONAL.FIELDS<3> = dasIsAnOptionalField
            *
            MY.FIELDS<4>   = 'PERIOD.END.DATE'
            MY.OPERANDS<4> = 'LE'
            MY.DATA<4>     = THE.ARGS<4>
            MY.JOINS<4>    = 'AND'
            MY.OPTIONAL.FIELDS<4> = dasIsAnOptionalField
            *
            MY.FIELDS<5>   = 'CURRENCY'
            MY.OPERANDS<5> = 'EQ'
            MY.DATA<5>     =  THE.ARGS<5>
            MY.JOINS<5>    = 'AND'
            MY.OPTIONAL.FIELDS<5> = dasIsAnOptionalField
            *
            MY.FIELDS<6>   = 'REPORT.LINE'
            MY.OPERANDS<6> = 'EQ'
            MY.DATA<6>     =  THE.ARGS<6>
            MY.JOINS<6>    = 'AND'
            MY.OPTIONAL.FIELDS<6> = dasIsAnOptionalField
            *
            MY.FIELDS<7>   = 'PERIOD.END.DATE'
            MY.OPERANDS<7> = 'EQ'
            MY.DATA<7>     =  THE.ARGS<7>
            MY.OPTIONAL.FIELDS<7> = dasIsAnOptionalField

        CASE MY.CMD = dasReStatLineBalForEBuildPlReportWork ;* for E.BUILD.PL.REPORT.WORK
            MY.FIELDS   = '(LINE.NAME' : FM : 'LINE.NAME' : FM : 'LINE.NAME'      : FM : 'PERIOD.END.DATE' : FM : 'PERIOD.END.DATE'
            MY.OPERANDS = 'EQ'         : FM : 'EQ'        : FM : 'EQ'             : FM : 'GE'              : FM : 'LE'
            MY.DATA     = THE.ARGS<1>  : FM : THE.ARGS<2> : FM : THE.ARGS<3>: ')' : FM : THE.ARGS<4>       : FM : THE.ARGS<5>
            MY.JOINS    = 'OR'         : FM : 'OR'        : FM : 'AND'            : FM : 'AND'
            MY.SORT     = "BY PERIOD.END.DATE BY CURRENCY BY LINE.NAME"

        CASE MY.CMD  = dasReStatLineBalForeEqPeriodEndPlReportWork ;* for E.BUILD.PL.REPORT.WORK
            MY.FIELDS   = '(LINE.NAME' : FM : 'LINE.NAME' : FM : 'LINE.NAME'      : FM : 'PERIOD.END.DATE'
            MY.OPERANDS = 'EQ'         : FM : 'EQ'        : FM : 'EQ'             : FM : 'EQ'
            MY.DATA     = THE.ARGS<1>  : FM : THE.ARGS<2> : FM : THE.ARGS<3>: ')' : FM : THE.ARGS<4>
            MY.JOINS    = 'OR'         : FM : 'OR'        : FM : 'AND'
            MY.SORT     = "BY PERIOD.END.DATE BY CURRENCY BY LINE.NAME"

        CASE MY.CMD = dasReStatLineBalBuildClosingBalanceByReportline
            MY.FIELDS   = 'REPORT.NAME' : FM : 'CURRENCY'  : FM : 'PERIOD.END.DATE'
            MY.OPERANDS = 'EQ'          : FM : 'EQ'        : FM : 'EQ'
            MY.DATA     = THE.ARGS<1>   : FM : THE.ARGS<2> : FM : THE.ARGS<3>
            MY.JOINS    = 'AND'         : FM : 'AND'
            MY.SORT = 'BY REPORT.LINE'
            MY.OPTIONAL.FIELDS<2> = dasIsAnOptionalField

        CASE MY.CMD = dasReStatLineBalByCompanyId ; * Select only the id for that company in multibook setup
            MY.FIELDS = '@ID'
            MY.OPERANDS = 'LK'
            MY.DATA = dasWildcard:'*':THE.ARGS<1>
            
       CASE MY.CMD = dasReStatLineBalEnqSel
           IF THE.ARGS<1> NE '' THEN
             GOSUB FORM.SEL.CRITERIA
           END
           IF THE.ARGS<5> NE '' THEN
             MY.SORT<1> = THE.ARGS<5>
           END        
       
        CASE OTHERWISE
            ERROR.MSG = 'UNKNOWN.QUERY'
    END CASE
    RETURN
*** </region>
*** <region name= FORM.SEL.CRITERIA>
*** <desc>Form selection criteria</desc>

FORM.SEL.CRITERIA:


    SELECTION.FIELDS = THE.ARGS<1>
    SELECTION.OPERAND = THE.ARGS<2>
    SELECTION.VALUES = THE.ARGS<3>
    SELECTION.JOINS = THE.ARGS<4>

    TOTAL.FIELDS = DCOUNT(SELECTION.FIELDS,@VM)

    FOR FIELD.COUNT = 1 TO TOTAL.FIELDS
        MY.FIELDS<FIELD.COUNT>  = SELECTION.FIELDS<1,FIELD.COUNT>
        MY.OPERANDS<FIELD.COUNT> = SELECTION.OPERAND<1,FIELD.COUNT>
        MY.DATA<FIELD.COUNT>    = SELECTION.VALUES<1,FIELD.COUNT>

        IF FIELD.COUNT GT 1 THEN
            JOINS.COUNT = FIELD.COUNT - 1
            MY.JOINS<JOINS.COUNT> = SELECTION.JOINS<1,JOINS.COUNT>
        END

    NEXT FIELD.COUNT
    RETURN

*** </region>
*-----------------------------------------------------------------------------
    END

