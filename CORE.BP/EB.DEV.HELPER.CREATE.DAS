* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-218</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.DEV.HELPER.CREATE.DAS( APPLICATION.NAME, ERROR.MSG)
*-----------------------------------------------------------------------------
* Program Description
*-----------------------------------------------------------------------------
* Modification History :
*
* 02/10/06 - BG_1000121174
*            Created to allow basic DAS templates to be automatically
*            generated.
*
* 22/09/09 - EN_10004355
*            Replace Globus.BP with T24.BP in T24 Server Code
*
* 25/11/2009 BG_100025913
*            Soft code the folder named T24.BP
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
*-----------------------------------------------------------------------------

      GOSUB INITIALISE
      GOSUB CREATE.DAS.INSERT ; * Creates a new DAS insert I_DAS.app_name
      GOSUB CREATE.DAS.NOTES.INSERT ; * Creates a new DAS insert I_DAS.app_name.NOTES
      GOSUB CREATE.DAS.PROGRAM ; * Creates a new DAS program DAS.app_name

      RETURN

*** <region name= INITIALISE>
INITIALISE:
*** <desc>initialises variables and opens files</desc>
      BEGIN CASE
         CASE UNASSIGNED(APPLICATION.NAME)
            ERROR.MSG = 'MUST ASSIGN APPLICATION NAME'
         CASE APPLICATION.NAME EQ ''
            ERROR.MSG = 'MUST ASSIGN APPLICATION NAME'
         CASE 1

*... initialise template program names
            ID.DAS.INSERT.TEMPLATE = 'I_DAS.TEMPLATE'
            ID.DAS.NOTES.INSERT.TEMPLATE = 'I_DAS.TEMPLATE.NOTES'
            ID.DAS.TEMPLATE = 'DAS.TEMPLATE'

*... initialise new program names
            ID.DAS.INSERT = 'I_DAS.':APPLICATION.NAME
            ID.DAS.NOTES.INSERT = 'I_DAS.':APPLICATION.NAME:'.NOTES'
            DAS.NAME = 'DAS.':APPLICATION.NAME

*... initialise mixedcase table name
            THIS.DELIMITER = '.'
            WORDS.TO.CONVERT = APPLICATION.NAME
            GOSUB CONVERT.TO.MIXED.CASE ; * Converts a delimited list of words to a mixed case statement.
            MIXED.CASE.APP.NAME = MIXED.CASE.WORDS

*... open files
            FN.GLOBUS.BP = T24$BP
            F.GLOBUS.BP = ''
            OPEN FN.GLOBUS.BP TO F.GLOBUS.BP ELSE
               ERROR.MSG = 'CANT OPEN FILE - ':FN.GLOBUS.BP
            END

            FN.BP = 'BP'
            F.BP = ''
            OPEN FN.BP TO F.BP ELSE
               ERROR.MSG = 'CANT OPEN FILE - ':FN.BP
            END

      END CASE
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= CREATE.DAS.INSERT>
CREATE.DAS.INSERT:
*** <desc>Creates a new DAS insert I_DAS.app_name</desc>
      IF NOT(ERROR.MSG) THEN
         ID.TEMPLATE.PROGRAM = ID.DAS.INSERT.TEMPLATE
         GOSUB READ.TEMPLATE.PROGRAM ; * Gets a program from T24.BP
         ID.PROGRAM = ID.DAS.INSERT
         GOSUB LOCK.NEW.PROGRAM ; * Gets a lock on the new program
         GOSUB MODIFY.PROGRAM.FILE
         GOSUB WRITE.NEW.PROGRAM ; * writes the new program to the file
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= CREATE.DAS.NOTES.INSERT>
CREATE.DAS.NOTES.INSERT:
*** <desc>Creates a new DAS insert I_DAS.app_name.NOTES</desc>
      IF NOT(ERROR.MSG) THEN
         ID.TEMPLATE.PROGRAM = ID.DAS.NOTES.INSERT.TEMPLATE
         GOSUB READ.TEMPLATE.PROGRAM ; * Gets a program from T24.BP
         ID.PROGRAM = ID.DAS.NOTES.INSERT
         GOSUB LOCK.NEW.PROGRAM ; * Gets a lock on the new program
         GOSUB MODIFY.PROGRAM.FILE
         GOSUB WRITE.NEW.PROGRAM ; * writes the new program to the file
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= CREATE.DAS.PROGRAM>
CREATE.DAS.PROGRAM:
*** <desc>Creates a new DAS program DAS.app_name</desc>
      IF NOT(ERROR.MSG) THEN
         ID.TEMPLATE.PROGRAM = ID.DAS.TEMPLATE
         GOSUB READ.TEMPLATE.PROGRAM ; * Gets a program from T24.BP
         ID.PROGRAM = DAS.NAME
         GOSUB LOCK.NEW.PROGRAM ; * Gets a lock on the new program
         GOSUB MODIFY.PROGRAM.FILE
         GOSUB WRITE.NEW.PROGRAM ; * writes the new program to the file
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= READ.TEMPLATE.PROGRAM>
READ.TEMPLATE.PROGRAM:
*** <desc>Gets a program from T24.BP</desc>
      IF NOT(ERROR.MSG) THEN
         R.PROGRAM = ''
         READ R.PROGRAM FROM F.GLOBUS.BP, ID.TEMPLATE.PROGRAM ELSE
            ERROR.MSG = 'ERROR - CANNOT READ ':ID.TEMPLATE.PROGRAM:' FROM ':F.GLOBUS.BP
            R.PROGRAM = ''
         END
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= LOCK.NEW.PROGRAM>
LOCK.NEW.PROGRAM:
*** <desc>Gets a lock on the new program</desc>
      IF NOT(ERROR.MSG) THEN
         R.RUBBISH = ''
         READU R.RUBBISH FROM F.BP, ID.PROGRAM THEN
            ERROR.MSG = ID.PROGRAM:' ALREADY EXISTS IN ':FN.BP
         END
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= WRITE.NEW.PROGRAM>
WRITE.NEW.PROGRAM:
*** <desc>writes the new program to the file</desc>
      IF NOT(ERROR.MSG) THEN
         WRITE R.NEW.PROGRAM TO F.BP, ID.PROGRAM ON ERROR
            ERROR.MSG = 'CANNOT WRITE ':ID.PROGRAM:' TO ':FN.BP
         END
      END
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= CONVERT.TO.MIXED.CASE>
CONVERT.TO.MIXED.CASE:
*** <desc>Converts a delimited list of words to a mixed case statement.</desc>
      MIXED.CASE.WORDS = WORDS.TO.CONVERT
* change into a space delimited sentence.
      CONVERT THIS.DELIMITER TO ' ' IN MIXED.CASE.WORDS
* change whole sentence to title case
      MIXED.CASE.WORDS = OCONV(MIXED.CASE.WORDS, 'MCT')
* trim out all spaces
      MIXED.CASE.WORDS = TRIM(MIXED.CASE.WORDS, ' ', 'A')
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= MODIFY.PROGRAM.FILE>
MODIFY.PROGRAM.FILE:
*** <desc>Modifies the program file</desc>
      R.NEW.PROGRAM = ''
      LOOP
         REMOVE PROGRAM.LINE FROM R.PROGRAM SETTING R.PROGRAM.MARK
      WHILE PROGRAM.LINE : R.PROGRAM.MARK
         BEGIN CASE
            CASE INDEX(PROGRAM.LINE, '* 15/03/06 - EN_10002858', 1)
* the original modification note for creating the template and all subsequent notes
* should be removed and replaced with a new created note.
               CONTAINS.STRING = '*-----------'
               COMMENT.OUT = ''
               GOSUB COMMENT.OR.REMOVE.UNTIL.FOUND ; * Remove comments until '*-----------' is found
               R.NEW.PROGRAM<-1> = '* ':OCONV(DATE(), 'D2'):' - Automatically Generated'

            CASE (ID.PROGRAM EQ DAS.NAME) AND INDEX(PROGRAM.LINE, 'CASE MY.CMD = DAS$ALL.IDS', 1)
* replace default dasAllIds case in DAS program
               CORRECT.INDENT = SPACE(INDEX(PROGRAM.LINE, 'CASE', 1) - 1)
               R.NEW.PROGRAM<-1> = CORRECT.INDENT : 'CASE MY.CMD = dasAllIds ;* Standard; returns all keys'
* comment out until 'CASE OTHERWISE' is found
               CONTAINS.STRING = 'CASE OTHERWISE'
               COMMENT.OUT = 1
               GOSUB COMMENT.OR.REMOVE.UNTIL.FOUND ; * Comment code until 'END CASE' is found
            CASE 1
* Correct query names and replaces TEMPLATE text in program line with application name
               GOSUB REPLACE.TEMPLATE.TEXT
         END CASE
         IF PROGRAM.LINE EQ '' THEN
* make sure any spacing lines are inserted.
            PROGRAM.LINE = '*'
         END
         R.NEW.PROGRAM<-1> = PROGRAM.LINE
      REPEAT

      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= REPLACE.QUERY.NAME>
REPLACE.QUERY.NAME:
*** <desc>Separate the PROGRAM.LINE into FIRST.PART, QUERY.NAME and LAST.PART
* convert the QUERY.NAME to correct format and reassemble into PROGRAM.LINE.</desc>
* get anything before query name from the sentence
      FIRST.PART = FIELD( PROGRAM.LINE , 'DAS.TEMPLATE$', 1)
* get the rest of the sentence including the query name
* NOTE! that we have removed 'DAS.TEMPLATE$' from the query name.
      LAST.PART = FIELD( PROGRAM.LINE , 'DAS.TEMPLATE$', 2)
* get the query name from the last part.
      QUERY.NAME = FIELD( LAST.PART, ' ', 1)
* everything after the query name
      LAST.PART = ' ':FIELD( LAST.PART, ' ', 2, 99)
      IF QUERY.NAME[1] EQ ")" THEN
* the query name is immediatly followed by a parenthasis in the notes template
* so we need to move it out of the query name and back where it belongs.
         QUERY.NAME = QUERY.NAME[1, LEN(QUERY.NAME) -1]
         LAST.PART = ')':LAST.PART
      END
* convert unknown part of query name to mixed case
      WORDS.TO.CONVERT = QUERY.NAME
      GOSUB CONVERT.TO.MIXED.CASE
* reassemble fixed part of query name with unknown part.
      QUERY.NAME = 'das':MIXED.CASE.APP.NAME:MIXED.CASE.WORDS
* reassemble whole sentence.
      PROGRAM.LINE = FIRST.PART:QUERY.NAME:LAST.PART
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= COMMENT.OR.REMOVE.UNTIL.FOUND>
COMMENT.OR.REMOVE.UNTIL.FOUND:
*** <desc>Comments out or removes code until CONTAINS.STRING is found</desc>
      LOOP
         REMOVE PROGRAM.LINE FROM R.PROGRAM SETTING R.PROGRAM.MARK
      WHILE PROGRAM.LINE : R.PROGRAM.MARK
      UNTIL INDEX(PROGRAM.LINE, CONTAINS.STRING, 1)
         IF COMMENT.OUT THEN
            GOSUB REPLACE.TEMPLATE.TEXT
            R.NEW.PROGRAM<-1> = '*':PROGRAM.LINE
         END
      REPEAT
      RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= REPLACE.TEMPLATE.TEXT>
REPLACE.TEMPLATE.TEXT:
*** <desc>* Correct query names and replaces TEMPLATE text in program line with application name</desc>
      IF INDEX(PROGRAM.LINE, 'DAS.TEMPLATE$', 1) THEN
* replaces the template query names with the correct name for the insert.
         GOSUB REPLACE.QUERY.NAME ; * Replaces the template version of the query name
      END
* always replace any occurences of TEMPLATE with the application name.
      CHANGE 'TEMPLATE' TO APPLICATION.NAME IN PROGRAM.LINE
      RETURN
*** </region>

* fin

   END
