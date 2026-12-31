*-----------------------------------------------------------------------------
* <Rating>-37</Rating>
*-----------------------------------------------------------------------------
* Version 1  1/9/01 Globus Release G12.1.00  GLOBUS Release No. 200508 30/06/05
*
      SUBROUTINE MD.SPLIT.SWIFT.TAG(SEQ1.TAG, DEAL.DETAIL, SEND.INFO,RECVS.NO)
*
* This program will split the TAG72, TAG77C , if either
* of them exceed stipulated no of lines  or the total size of M/D is
* more than 10,000.
*
* Incoming Parameter:
* DEAL.DETAIL     - This will hold the info for TAG77C
* SEND.INFO       - This will hold the info. for TAG72
*
* Outgoing Parameters:
* SEQ1.TAG       - This will hold the sequence tag
* DEAL.DETAIL     - This will hold the info for TAG77CA
* SEND.INFO       - This will hold the info. for TAG72A
*****************************************************************************
*
* 31/05/02 - BG_100001171
*            Fix for delivery related Bugs and maintaining the deal after
*            after an EOD when commission type is BEGIN
*
* 20/06/03 - CI_10010104
*            Changes in SEND.INFO field
*
*-----------------------------------------------------------------
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_MD.COMMON

$INSERT I_F.MD.DEAL
      EQU THRESHOLD TO 2000
      EQU MAX.MSG.SIZE TO 10000
      EQU MAX.LINES.77C TO 150
      EQU MAX.CHARS.77C TO 65
      EQU MAX.LINES.72 TO 6
      EQU MAX.CHARS.72 TO 35
      EQU LEN.TAG77C TO LEN(DEAL.DETAIL)
      EQU LEN.TAG72 TO LEN(SEND.INFO)

      GOSUB INITIALIZE
      IF MSG.SIZE <= MAX.MSG.SIZE AND LINES.TAG77C < MAX.LINES.77C AND LINES.TAG72 < MAX.LINES.72 THEN
         SEQ1.TAG<1,-1> = "1/1"
         RECVS.NO<1,-1> = CUST.NO
*         DEAL.DETAIL = LOWER(DEAL.DETAIL)
*         SEND.INFO = LOWER(SEND.INFO)
         CONVERT VM TO SM IN SEND.INFO   ; * CI_10010104
      END ELSE
         XVM = 1
         NO.OF.MSGS = 0
         NO.MSG.1 = INT(LINES.TAG77C/MAX.LINES.77C) + (MOD(LINES.TAG77C,MAX.LINES.77C) # 0)
         NO.MSG.2 = INT(LINES.TAG72/MAX.LINES.72) + (MOD(LINES.TAG72,MAX.LINES.72) # 0)
         IF NO.MSG.1 > NO.MSG.2 THEN
            NO.OF.MSGS = NO.MSG.1
         END ELSE
            NO.OF.MSGS = NO.MSG.2
         END
         SEQ1.TAG<1,-1> = "1/":NO.OF.MSGS
         RECVS.NO<1,-1> = CUST.NO
         GOSUB FORMAT.MAIN.SWIFT
      END
      RETURN

FORMAT.MAIN.SWIFT:
      MT.SIZE = LEN.TAG77C + THRESHOLD
      IF MT.SIZE < MAX.MSG.SIZE AND LINES.TAG77C <= MAX.LINES.77C THEN
         LINES.TAG77C = 0
*         DEAL.DETAIL = LOWER(DEAL.DETAIL)
         CONVERT VM TO SM IN DEAL.DETAIL
      END ELSE
         MT.STR = DEAL.DETAIL
         LINES = LINES.TAG77C
         MAX.LINES = MAX.LINES.77C
         GOSUB UPDATE.EXTENDED.MSG
         DEAL.DETAIL = SWIFT.STR
      END

      XVM = 1
      MT.SIZE += LEN.TAG72
      IF MT.SIZE < MAX.MSG.SIZE AND LINES.TAG72 <= MAX.LINES.72 THEN
         LINES.TAG72 = 0
*         SEND.INFO = LOWER(SEND.INFO)
         CONVERT VM TO SM IN SEND.INFO
      END ELSE
         MT.STR = SEND.INFO
         LINES = LINES.TAG72
         MAX.LINES = MAX.LINES.72
         GOSUB UPDATE.EXTENDED.MSG
         SEND.INFO = SWIFT.STR
      END

      RETURN

UPDATE.EXTENDED.MSG:
      XSM = 0
      STR.TAG = LOWER(MT.STR)
      SWIFT.STR = ''
      LOOP
         ITEM = ''
         REMOVE ITEM FROM STR.TAG SETTING FLG1
      WHILE ITEM:FLG1 DO
         IF XSM >= MAX.LINES THEN
            XSM = 1
            XVM += 1
            SEQ1.TAG<1,XVM> = XVM:"/":NO.OF.MSGS
            RECVS.NO<1,XVM> = CUST.NO
         END ELSE
            XSM += 1
         END
         SWIFT.STR<1,XVM,XSM> = ITEM
      REPEAT
      RETURN

INITIALIZE:
      MSG.SIZE = LEN.TAG77C + LEN.TAG72 + THRESHOLD
      LINES.TAG77C = DCOUNT(DEAL.DETAIL, SM)
      LINES.TAG72 = DCOUNT(SEND.INFO, SM)
      IF R.NEW(MD.DEA.RECEIVING.BANK) THEN         ; * BG_100001171 +
         CUST.NO = R.NEW(MD.DEA.RECEIVING.BANK)
      END ELSE
         CUST.NO = R.NEW(MD.DEA.BANK.ADDRESS)<1,1>
      END                                ; * BG_100001171 -
      RETURN

   END
