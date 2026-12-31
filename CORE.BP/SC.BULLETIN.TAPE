* Version 6 02/06/00  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>70</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE SC.BULLETIN.TAPE
*
*  This program began as a copy of SC.BULLETIN.LOAD but has been
*  heavily rewritten. (Peter Ryan June 1992)
*
* 05/06/98 - GB9800613
*            Make all operating system calls via a central routine
*
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.XT.SOURCES
$INSERT I_F.XT.TABLES
      EQU TRUE TO 1, FALSE TO 0
*
      CRT @(10,6): "Read sequential data from 1/2 '' tape unit nrmt8"
      CRT @(10,7):"LOAD TAPE + CONVERSION = TC"
      CRT @(10,8):"CONVERSION ONLY        =  C"
      CRT @(10,9):"EXIT PROGRAM           =  E"
*
      LOOP
         FINISH.LOOP = TRUE
         CRT @(10,14):SPACE(60)
         CRT @(10,10):SPACE(60):@(10,10):"SELECT OPTION : ":
         INPUT ANS
         BEGIN CASE
            CASE ANS = 'C'
               GOSUB LAB.CONVERT         ; * Convert Data
            CASE ANS = 'E'
               NULL                      ; * Do Nothing
            CASE ANS = 'TC'
               GOSUB TAPE.READ           ; * Read Data From Tape
               GOSUB LAB.CONVERT         ; * Convert Data
            CASE OTHERWISE
               CRT @(10,14):"Invalid selection. Press <RETURN> to continue : ":
               INPUT DUM,1:
               FINISH.LOOP = FALSE
         END CASE
      UNTIL FINISH.LOOP = TRUE DO
      REPEAT
*
      GOTO V$EXIT                        ; * Leave Subroutine
*
*---------
TAPE.READ:                               ; * Read Data From Tape
*---------
* -----------------------------------------------------------------
* First read is to read the header. Second call to dd get the data
* -----------------------------------------------------------------
      OPEN '','F.XT.DATA.FEEDS' TO F.XT.DATA.FEEDS ELSE
         EXECUTE 'CREATE.FILE F.XT.DATA.FEEDS 1'
      END
*
* GB9800613 s
      COMMAND = 'SH -c "dd if=/dev/rmt/3mn ibs=1800 cbs=1800 conv=ascii of=/usr/globus/bnk/bnk.run/F.XT.DATA000/BULLETIN"'
      RESULT = ""
      RETURN.CODE = ""
      CALL SYSTEM.CALL("EXECUTE","UNIX",COMMAND,RESULT,RETURN.CODE)
* GB9800613 e
*
* GB9800613 s
      COMMAND = 'SH -c "dd if=/dev/rmt/3m ibs=1800 cbs=1800 conv=ascii of=/usr/globus/bnk/bnk.run/F.XT.DATA000/BULLETIN"'
      RESULT = ""
      RETURN.CODE = ""
      CALL SYSTEM.CALL("EXECUTE","UNIX",COMMAND,RESULT,RETURN.CODE)
* GB9800613 e
*
      RETURN
*
*-----------
LAB.CONVERT:                             ; * Convert Data
*-----------
* ----------------------------------------------------------------
*  We have read the tape now we have to process it.
*  The key to F.BULLETIN is the Security number.
* ----------------------------------------------------------------
      TEXT = ""
      F.XT.TABLES = ""
      CALL OPF('F.XT.TABLES',F.XT.TABLES)
      MESSAGE.CODE.LIST = ""
      CALL DBR('XT.TABLES':FM:XT.TBL.EXTERNAL.VALUES,"TELEKURS.BULLETIN.CONTENTS",MESSAGE.CODE.LIST)
      IF MESSAGE.CODE.LIST = "" THEN
         TEXT := "CANNOT READ 'TELEKURS.BULLETIN.CONTENTS' FROM XT.TABLES"
      END
      F.XT.SOURCES = ''
      CALL OPF('F.XT.SOURCES',F.XT.SOURCES)
      XT.SOURCES.REC = '' ; ETEXT = ''
      CALL F.READ('F.XT.SOURCES','BULLETIN',XT.SOURCES.REC,F.XT.SOURCES,ETEXT)
      IF ETEXT NE '' THEN
         TEXT := "EBB.BULLETIN ":ETEXT
      END
      F.BULLETIN =''
      CALL OPF('F.BULLETIN',F.BULLETIN)
      F.FILE =''
      OPENSEQ 'F.XT.DATA.FEEDS','EBB.BULLETIN' TO F.FILE ELSE
         TEXT := "CAN'T OPEN BULLETIN TAPE FILE"
      END
      IF TEXT NE "" THEN
         CALL FATAL.ERROR('SC.BULLETIN.TAPE')
      END
*
      CLEARFILE F.BULLETIN
      CRT @(10,12):'PROCESSING SECURITY NUMBER : ':
      CRT @(10,15):'NUMBER OF DATA BLOCKS READ : ':
*
      N.REC = ''
      LAST.SEC.NUM = ''
      R.WRITE ='' ; SEC.CTR = 0
      POS =''
      FIRST = TRUE
      BLK.CTR = 1
      END.POS = 9999
      RECORD.TYPE = ""
      HEADER.REC = ""
      RECORD.LIST = ""
      RECORD.COUNT = DCOUNT(XT.SOURCES.REC<XT.SRC.REC.ID.VALUE>,VM)
      FOR CT = 1 TO RECORD.COUNT         ; * Build up array of record types.
         RECORD.TYPE = XT.SOURCES.REC<XT.SRC.REC.ID.VALUE,CT>
         IF RECORD.TYPE[2,3] NE '000' THEN         ; * i.e. Not a Header
            LOCATE RECORD.TYPE IN RECORD.LIST<1,1> BY 'AL' SETTING POS ELSE
               RECORD.LIST = INSERT(RECORD.LIST,1,POS;RECORD.TYPE)
            END
         END
      NEXT CT
      COUNTER = DCOUNT(RECORD.LIST,VM)
      GOSUB NEXT.DATA.BLOCK              ; * Read first block
*
*     Loop to find start of next record (i.e. next valid RECORD.TYPE)
*
      LOOP
         HOLD.POS = 1800
         FOR CT = 1 TO COUNTER
            POSN = INDEX(N.REC,RECORD.LIST<1,CT>,1)
            IF N.REC[POSN,10] MATCHES "10N" ELSE
               POSN = 1800
            END
            IF POSN LT HOLD.POS THEN
               HOLD.POS = POSN
               RECORD.TYPE = RECORD.LIST<1,CT>
            END
         NEXT CT
         IF HOLD.POS LT 1800 THEN
            GOSUB READ.RECORD            ; * Read Record From Data Feed
         END ELSE
            GOSUB NEXT.DATA.BLOCK        ; * Read In Next Block Of Data
         END
      UNTIL NEW.REC = 'END' DO
      REPEAT
*
      SEC.NUM = ""
      LOCATE LAST.RECORD.TYPE IN XT.SOURCES.REC<XT.SRC.REC.ID.VALUE,1> SETTING POSIT THEN
         MAX.LENGTH = XT.SOURCES.REC<XT.SRC.REC.LENGTH,POSIT>
         END.POS = MAX.LENGTH - 17       ; * 17 For 'FRONT', 'RECORD.TYPE' etc.
      END
      GOSUB BUILD.RECORD                 ; * Build R.WRITE
      CRT @(10,18):'SECURITIES WRITTEN TO FILE : ':SEC.CTR:
      INPUT XX
      CRT "FINISHED"
      GOTO V$EXIT                        ; * Leave Subroutine
*
*-----------
READ.RECORD:
*-----------
*
      NEW.POS = HOLD.POS
      SEC.NUM = N.REC[NEW.POS + 4,9]     ; * KEY TO NEW FILE
      IF FIRST NE TRUE THEN
         END.POS = NEW.POS - 5
         IF SEC.NUM NE LAST.SEC.NUM THEN
            HEADER.REC = ''
         END
         GOSUB TEST.FOR.HEADER
*
         LOCATE LAST.RECORD.TYPE IN XT.SOURCES.REC<XT.SRC.REC.ID.VALUE,1> SETTING POSIT THEN
            MAX.LENGTH = XT.SOURCES.REC<XT.SRC.REC.LENGTH,POSIT> - 17
            IF MAX.LENGTH LT END.POS THEN          ; * Test length against maximum length
               END.POS = MAX.LENGTH      ; * 17 For 'FRONT', 'RECORD.TYPE' etc.
            END ELSE
               LOST.LENGTH = MAX.LENGTH - END.POS
               IF LOST.LENGTH > 4 THEN
                  LOST.LENGTH = 4
               END
               END.POS = END.POS + LOST.LENGTH
            END
         END
         GOSUB BUILD.RECORD              ; * Build R.WRITE
      END ELSE
         FIRST = FALSE
         HDR.POS = INDEX(N.REC[1,NEW.POS],SEC.NUM,1)
         IF HDR.POS THEN
            HDR.POS = HDR.POS - 9
            IF N.REC[HDR.POS+9,6] MATCHES "6N" THEN
               TEST.CHAR = N.REC[HDR.POS+6,1]
               ACT.CHAR = CHARX(SEQX(TEST.CHAR) - 16)        ; * Convert from A to 1, B to 2 etc.
               TEST.CODE = ACT.CHAR:N.REC[HDR.POS+7,2]
               LOCATE TEST.CODE IN MESSAGE.CODE.LIST<1,1> SETTING POSITION THEN
                  R.WRITE<-1> = N.REC[HDR.POS+1,54]          ; * Set-up Header
               END
            END
         END
         FRONT = N.REC[NEW.POS - 4,4]
         N.REC = N.REC[NEW.POS + 13,1800]
         LAST.RECORD.TYPE = RECORD.TYPE
         LAST.SEC.NUM = SEC.NUM
      END
      RETURN
*
*---------------
TEST.FOR.HEADER:
*---------------
*
      HDR.POS = INDEX(N.REC[1,END.POS],SEC.NUM,1)
      IF HDR.POS THEN
         HDR.POS = HDR.POS - 9
         IF N.REC[HDR.POS+9,6] MATCHES "6N" THEN
            TEST.CHAR = N.REC[HDR.POS+6,1]
            ACT.CHAR = CHARX(SEQX(TEST.CHAR) - 16)           ; * Convert from A to 1, B to 2 etc.
            TEST.CODE = ACT.CHAR:N.REC[HDR.POS+7,2]
            LOCATE TEST.CODE IN MESSAGE.CODE.LIST<1,1> SETTING POSITION THEN
               HEADER.REC = N.REC[HDR.POS+1,54]    ; * Set-up Header
               END.POS = HDR.POS         ; * Remove Header from record
            END
         END
      END
*
      RETURN
*
*------------
BUILD.RECORD:                            ; * Build R.WRITE
*------------
*
      R.WRITE<1,-1> = FRONT:LAST.RECORD.TYPE:LAST.SEC.NUM:N.REC[1,END.POS]
      IF LAST.SEC.NUM THEN
         IF LAST.SEC.NUM <> SEC.NUM THEN
            GOSUB WRITE.RECORD           ; * Write record to F.BULLETIN
            R.WRITE = ''
         END
      END
      IF HEADER.REC THEN
         R.WRITE<1,-1> = HEADER.REC
         HEADER.REC = ''
      END
      FRONT = N.REC[NEW.POS - 4,4]
      N.REC = N.REC[NEW.POS + 13,9999]
      LAST.RECORD.TYPE = RECORD.TYPE
      LAST.SEC.NUM = SEC.NUM
      RETURN
*
*------------
WRITE.RECORD:                            ; * Write R.WRITE to F.BULLETIN
*------------
*
      CONVERT " " TO 0 IN LAST.SEC.NUM
      LAST.SEC.NUM = LAST.SEC.NUM[1,6]:"-":LAST.SEC.NUM[7,3]
      CRT @(50,12):LAST.SEC.NUM:
      SEC.CTR +=1
      WRITE R.WRITE ON F.BULLETIN,LAST.SEC.NUM
      RETURN
*
* --------------
NEXT.DATA.BLOCK:                         ; * Read In Next Block of Data
* --------------
*
      CRT @(50,15):BLK.CTR
      BLK.CTR +=1
      READBLK NEW.REC FROM F.FILE,1800 THEN
         NEW.REC = ICONV(NEW.REC,"MCU")  ; * Convert to uppercase.
         N.REC = N.REC:NEW.REC
         POS = INDEX(N.REC,"998":CHARX(10),1)      ; * Remove end of block marker
         IF POS THEN
            N.REC = N.REC[1,POS-1]:SPACE(3):N.REC[POS+3,1900]
         END
         CONVERT CHARX(10) TO "" IN N.REC          ; * Strip out line feeds.
      END ELSE
         NEW.REC = 'END'
      END
      RETURN
*
*----
V$EXIT:                                  ; * Leave Program (Bye bye!)
*----
*
   END
