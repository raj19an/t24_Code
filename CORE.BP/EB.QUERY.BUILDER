*-----------------------------------------------------------------------------
* <Rating>-135</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EB.QUERY.BUILDER(TABLE.NAME, FIELD.LIST, OPERAND.LIST, MY.OPTIONAL.FIELDS, DATA.LIST, JOIN.LIST, SORT.LIST,OPEN.LIST, CLOSE.LIST,LIST.SIZE, PRE.SELECT.LIST, THE.LIST)
*-----------------------------------------------------------------------------
* Creates JQL or SQL from the specified selection criteria
* Out:
* o THE.LIST - List of keys
*-----------------------------------------------------------------------------
* Modifications:
* -------------
* 15/03/06 - EN_10002858
*            Creation
*            Ref:SAR-2006-03-07-0002
*
* 10/05/06 - BG_100010883
*            The following changes to the CREATE.JQL section:
*            1) Converts LK and UL to LIKE and UNLIKE.
*            2) Adds double quotes around the data items - so you don't need to supply
*            these now.
*            3) Added place holders for RG and NR - though we might not need to
*            support these (they can be expressed as a combination of GE/ GT and LE / LT)
*
* 22/11/06 - BG_100012469
*            Introducing optional fields
*
* 29/11/06 - BG_100012499
*            DAS Parenthesis - allow use of parentheses (brackets) in order to
*            build up complex joins.
*
* 29/12/06 - BG_100012561
*            Modified to return query for use with BATCH.BUILD.LIST or
*            description for use in testing.
*
* 18/01/07 - BG_100012765
*            Quoting of data modified and dasWildcard used instead of "...".
*
* 28/02/07 - BG_100013154
*            FATAL ERROR if the select in EB.READLIST fails.
*
* 07/03/07 - CI_10047680
*            DAS RESULTS
*
* 12/03/07 - BG_100013294
*            1.IGNORE.THIS.FIELD did not work if data was mixed into variable.
*            2.Join suffix without logic causing problems when fields ignored.
*            3.Enable opening of VOC without prefixing F.
*
* 18/07/07 - BG_100014669
*            Report bracket mismatch without setting E and report in FATAL
*
* 14/12/07 - BG_100016334
*            Error in EB.QUERY.BUILDER when full file name is specified.
*
* 14/12/07 - BG_100016593 / TTS0807769
*            Removed code change made in BG_100016334 and made the change
*            required in EU.CONVERSION.PROCESS.RUN.
*
* 15/05/09 - CI_10062887(HD0829939)
*            SELECT with sort option BY @ID replaced with SSELECT.
*
* 27/10/10 - Story 33723 / Task 95846
*            Amended to include brackets and sample size in the query
*            statement. Allow a pre list to be passed.
*----------------------------------------------------------------------------
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_DAS.COMMON
    $INSERT I_F.STANDARD.SELECTION

*-----------------------------------------------------------------------------

    GOSUB INITIALISE          ;* Initialise variables

    JQL = 1         ;* Hard code to always create JQL for now...

    GOSUB GET.TABLE.NAME      ;* Make sure we use the correct file!

    BEGIN CASE
    CASE JQL
        GOSUB CREATE.JQL      ;* Create the JQL command
    END CASE

    GOSUB CHECK.CMD ;* BG_100012499 S/E

    BEGIN CASE
    CASE dasMode EQ dasReturnQuery OR dasMode EQ dasReturnDescription
        THE.LIST = MY.CMD
        GOSUB FIND.FIELDS
        FIELD.LIST = WARNING.LIST
    CASE JQL
        IF ETEXT = '' THEN
            IF PRE.SELECT.LIST # "" THEN    ;* List of keys to main file
               SELECT PRE.SELECT.LIST      ;* Make this active
            END
            dasCall = 1       ;*CI_10047680 S/E
            CALL EB.READLIST(MY.CMD,THE.LIST,'','','')
        END
        dasCall = 0 ;*CI_10047680 E
        IF ETEXT NE '' THEN
            TEXT = ETEXT : ' in ' : TABLE.NAME
            CALL FATAL.ERROR('EB.QUERY.BUILDER')
        END
    CASE OTHERWISE
    END CASE

    RETURN
*-----------------------------------------------------------------------------
*** <region name= INITIALISE>
INITIALISE:
*** <desc>Initialise variables</desc>

    ETEXT = ''

* If mode isn't assigned, return results
    IF UNASSIGNED(dasMode) THEN
        dasMode = dasReturnResults
    END

*... the wildcard to be substituted for dasWildcard.
    JQL.WILDCARD = '...'

*... the list of keys to be returned.
    THE.LIST = ''

*... file name to pass to OPF.
    IF TABLE.NAME[1,2] = 'F.' OR TABLE.NAME = 'VOC' THEN
        FN.TABLE.NAME = TABLE.NAME
    END ELSE
        FN.TABLE.NAME = 'F.':TABLE.NAME
    END

    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= GET.TABLE.NAME>
GET.TABLE.NAME:
*** <desc>Make sure we use the correct file!</desc>
    F.TABLE.NAME = ''
    CALL OPF(FN.TABLE.NAME,F.TABLE.NAME)
    MY.TABLE = FN.TABLE.NAME

    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= CREATE.JQL>
CREATE.JQL:
*** <desc>Create the JQL command</desc>
    IF INDEX(SORT.LIST,'BY @ID',1) THEN ;*check sorting By @ID
        MY.CMD = 'SSELECT ' : MY.TABLE  ;*select command with SSELECT
        CHANGE 'BY @ID' TO '' IN SORT.LIST        ;*remove BY @ID from  SORT.LIST
    END ELSE
        MY.CMD = 'SELECT ' : MY.TABLE   ;*otherwise
    END
    ROW.POINTER = 0

* Number of fields included in the query (optional fields not used are not
* included in this count).
    FIELDS.USED = 0
*
    LOOP
        ROW.POINTER +=1
        REMOVE FIELD.ID FROM FIELD.LIST SETTING FIELD.MARK
    WHILE FIELD.ID : FIELD.MARK
        MY.OPERAND = OPERAND.LIST<ROW.POINTER>
        BEGIN CASE
        CASE MY.OPERAND = 'LK'
            MY.OPERAND = 'LIKE'
        CASE MY.OPERAND = 'UL'
            MY.OPERAND = 'UNLIKE'
        END CASE
* Open and Close Brackets
        MY.OPEN = OPEN.LIST<ROW.POINTER>
        MY.CLOSE = CLOSE.LIST<ROW.POINTER>

* Is this an optional field and should we ignore it this time?

        MY.DATA.PART = DATA.LIST<ROW.POINTER>

        IS.OPTIONAL.FIELD = MY.OPTIONAL.FIELDS<ROW.POINTER> EQ dasIsAnOptionalField
        IGNORE.THIS.FIELD = INDEX(MY.DATA.PART,dasDoNotUseThisOptionalField,1)
        USE.THIS.FIELD = NOT(IS.OPTIONAL.FIELD AND IGNORE.THIS.FIELD)

        BEGIN CASE
        CASE dasMode EQ dasReturnDescription AND IS.OPTIONAL.FIELD
* Tildes around data value when displaying the statement and it is an optional field.
            QUOTE.TYPE = '~'  ;* BG_100012499 S
            DATA.PART = MY.DATA.PART
            GOSUB ENQUOTE.VALUES        ;* BG_100012499 E
            MY.DATA.PART = DATA.PART
        CASE INDEX(MY.DATA.PART, '"', 1)          ;* Already contains double quotes
*... do not add quotes as this already contains them
        CASE INDEX(MY.DATA.PART, "'", 1)          ;* Already contains single quotes
*... do not add quotes as this already contains them
        CASE OTHERWISE        ;* We need to add quotes
            GOSUB ADD.QUOTES.TO.JQL.DATA

        END CASE

        ROW.TEXT = MY.OPEN : FIELD.LIST<ROW.POINTER> : ' ' :MY.OPERAND : ' ' : MY.DATA.PART : MY.CLOSE

* Ignore optional fields when not in display mode.
        IF dasMode EQ dasReturnDescription OR USE.THIS.FIELD THEN
* Inc FIELDS.USED when a field made it to MY.CMD, enables joins only where fields exist beforehand to join.
* Use : Optional may of stopped field 1 from being used so we can't assume a join every time.
            FIELDS.USED += 1

* If this is the first field used, ensure WITH is prefixed.
            IF FIELDS.USED EQ 1 THEN
                ROW.TEXT = "WITH " : ROW.TEXT
            END

* If on field 2 onwards, check for a join from previous field
            IF ROW.POINTER GT 1 AND JOIN.LIST<ROW.POINTER - 1> THEN
* Make sure we have a field before applying join
                IF FIELDS.USED > 1 THEN
                    ROW.TEXT = JOIN.LIST<ROW.POINTER - 1> : ' ' : ROW.TEXT
                END
            END

            MY.CMD := ' ' : ROW.TEXT

        END
    REPEAT
    MY.CMD := ' ':SORT.LIST
    
* Add sample size if required.
    LIST.SIZE = LIST.SIZE + 0
    IF LIST.SIZE > 0 THEN
       MY.CMD := ' SAMPLE ':LIST.SIZE
    END
    
    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= ENQUOTE.VALUES>
*** <desc>Add quote marks around the DATA.PART given</desc>
ENQUOTE.VALUES:
* Surround DATA.PART with quotes, appending any closing parenthesis after the
* quote mark rather than inside it.  Concatenation is used here to add the
* quotes rather than DQUOTE as the tilde (~) may be used if this is an optional
* field and we the DISPLAY.FLAG is set (BG_100012499).

    IF DATA.PART[1] = ")" THEN
        DATA.PART.LEN = INDEX(DATA.PART,')',1)-1
        BRKT.PART.LEN = LEN(DATA.PART) - DATA.PART.LEN
        ACTUAL.DATA.PART = QUOTE.TYPE : DATA.PART[1,DATA.PART.LEN] : QUOTE.TYPE
        DATA.PART = ACTUAL.DATA.PART : DATA.PART[DATA.PART.LEN+1,BRKT.PART.LEN]
    END ELSE
        DATA.PART = QUOTE.TYPE : DATA.PART : QUOTE.TYPE
    END

    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= ADD.QUOTES.TO.JQL.DATA>
ADD.QUOTES.TO.JQL.DATA:
*** <desc>This paragraph takes adds properly formed quotes to a JQL data value.</desc>
    NUM.DATA.PARTS = DCOUNT(MY.DATA.PART, VM)
    IF NUM.DATA.PARTS EQ 0 THEN
*... make sure we add quotes to null.
        NUM.DATA.PARTS = 1
    END
*... The data can be multi-valued

    QUOTED.DATA.PART = ''
    FOR PART.NUM = 1 TO NUM.DATA.PARTS
        THIS.DATA.PART = MY.DATA.PART<1,PART.NUM>
        IF PART.NUM GT 1 THEN
            QUOTED.DATA.PART := " "
        END
        IF INDEX(MY.OPERAND, 'LIKE', 1) THEN
*... need to nest quotes around the wildcard operator to make sure that
*... the query interpreter does not try to pattern match against literal data.
            GOSUB SQUOTE.AROUND.JQL.WILDCARDS
            THIS.DATA.PART = SQUOTED.DATA.ITEM
        END
*... just put double quotes around the data.
        QUOTE.TYPE = '"'
        DATA.PART = THIS.DATA.PART
        GOSUB ENQUOTE.VALUES
        THIS.DATA.PART = DATA.PART
        QUOTED.DATA.PART := THIS.DATA.PART
    NEXT PART.NUM
    MY.DATA.PART = QUOTED.DATA.PART
    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= SQUOTE.AROUND.JQL.WILDCARDS>
SQUOTE.AROUND.JQL.WILDCARDS:
*** <desc>Nest quotes around the wildcard operator to make sure that the query
* interpreter does NOT try TO pattern MATCH against literal data. </desc>
    THIS.DATA.PART.LENGTH = LEN(THIS.DATA.PART)
    NUM.OF.WILDCARDS = DCOUNT(THIS.DATA.PART, dasWildcard)
    SQUOTED.DATA.ITEM = ''
    FOR COUNTER = 1 TO NUM.OF.WILDCARDS
        LITERAL.DATA.PART = FIELD(THIS.DATA.PART, dasWildcard, COUNTER)
        IF COUNTER NE 1 THEN
* substitute the JQL wildcard for the DAS wildcard
            SQUOTED.DATA.ITEM := JQL.WILDCARD
* Remove this when dasWildcard is changed to be something other than '...'
            GOSUB DONT.QUOTE.DOTS.IN.JQL
        END
        IF LITERAL.DATA.PART NE '' THEN
            QUOTE.TYPE = "'"
            DATA.PART = LITERAL.DATA.PART
            GOSUB ENQUOTE.VALUES
            LITERAL.DATA.PART = DATA.PART
        END
        SQUOTED.DATA.ITEM := LITERAL.DATA.PART
    NEXT COUNTER
    RETURN
*** </region>
*-----------------------------------------------------------------------------
* THIS PARAGRAPH BECOMES REDUNDANT WHEN dasWildcard is changed from '...'
*** <region name= DONT.QUOTE.DOTS.IN.JQL>
DONT.QUOTE.DOTS.IN.JQL:
*** <desc>While dasWildcard is '...' and the data could contain dots there is the
* potental FOR ambiguity. When there are 4 dots IN A row we DO NOT know IF we want
* the literal dot TO be the first OR last of the set. BY APPENDING all the dots TO
* the STRING wildcard we will get both.
* THIS SHOULD BE REMOVED WHEN dasWildcard IS CHANGED TO SOMETHING OTHER THAN '...'</desc>
*... This is only relevent when the DAS and JQL wildcards are both '...'
    IF JQL.WILDCARD EQ dasWildcard THEN
        NUM.OF.DOTS = 0
        LOOP
        WHILE LITERAL.DATA.PART[NUM.OF.DOTS+1, 1] EQ '.'
            NUM.OF.DOTS += 1
        REPEAT
*... move any additional dots from the literal part to the wildcard part
        SQUOTED.DATA.ITEM := LITERAL.DATA.PART[1,NUM.OF.DOTS]
        STR.LEN = LEN(LITERAL.DATA.PART)
        LITERAL.DATA.PART = LITERAL.DATA.PART[NUM.OF.DOTS + 1,STR.LEN- NUM.OF.DOTS]
    END
    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= FIND.FIELDS>
FIND.FIELDS:
*** <desc>Check field types used in the selection</desc>
* Check each field that is used in the selection, and if it is not a data field
* then add this to the the warning list.
    WARNING.LIST = ''
    SS.ID = FN.TABLE.NAME['.',2,99]['$',1,1]
    R.SS = ''
    FIELD.LIST = FIELD.LIST   ;* reset the remove pointer
    CALL GET.STANDARD.SELECTION.DETS(SS.ID,R.SS)
    LOOP
        REMOVE FIELD.ID FROM FIELD.LIST SETTING FIELD.MARK
    WHILE FIELD.ID : FIELD.MARK
        LOCATE FIELD.ID IN R.SS<SSL.SYS.FIELD.NAME,1> SETTING FOUND.POS THEN
            IF R.SS<SSL.SYS.TYPE,FOUND.POS> <> 'D' THEN
                WARNING.LIST<-1> = FIELD.ID : ' type is ' : R.SS<SSL.SYS.TYPE,FOUND.POS>
            END
        END ELSE
            WARNING.LIST<-1> = FIELD.ID : ' not on standard selection'
        END
    REPEAT
    RETURN
*** </region>
*-----------------------------------------------------------------------------
*** <region name= CHECK.CMD>
*** <desc>Generic proofing checks for MY.CMD.</desc>
CHECK.CMD:

* Generic proofing checks for MY.CMD.
* 1. Parenthesis checking for BG_100012499 - opening and closing parentheses
*    should match.

* Check that the number of opening brackets are equal to the number of closing
* brackets

    NUM.CLOSE.BRACKETS = COUNT(MY.CMD,')')
    NUM.OPEN.BRACKETS = COUNT(MY.CMD,'(')

    IF NUM.OPEN.BRACKETS = NUM.CLOSE.BRACKETS THEN

* Check each character in sequence.  BRACKET.STATE holds a number representing
* the parenthesis level and should never be less than zero i.e. an open bracket
* should always precede the close bracket to which it is paired.

        TMAX = LEN(MY.CMD)
        TPOS = 0
        BRACKET.STATE = 0
        LOOP
            TPOS += 1
        WHILE ETEXT = '' AND TPOS LE TMAX DO
            TCHAR = MY.CMD[TPOS,1]
            BEGIN CASE
            CASE TCHAR = '('
                BRACKET.STATE += 1
            CASE TCHAR = ')'
                BRACKET.STATE -= 1
            END CASE
            IF BRACKET.STATE LT 0 THEN  ;* There has been a close before an open
                ETEXT = 'BRACKET MISMATCH, CLOSE BEFORE OPEN'
            END
        REPEAT

    END ELSE
        ETEXT = "BRACKET MISMATCH, NUMBER OF '(' NOT EQUAL TO ')'"    ;* number of '('s not equal to number of ')'s
    END

    RETURN
*** </region>

* interesting comment.

END
