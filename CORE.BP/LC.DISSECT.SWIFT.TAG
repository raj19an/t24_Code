* Version 3 06/06/01  GLOBUS Release No. 200510 29/09/05
*-----------------------------------------------------------------------------
* <Rating>-75</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE LC.DISSECT.SWIFT.TAG(SEQ1.TAG, GOODS.DESC, DOCS.REQ,
         CONDS.DESC, RECVS.NO, SEQ2.TAG, ADD.GOODS, ADD.DOCS, ADD.CONDS)
*
* This program will split the TAG45, TAG46 and TAG47, if either
* of them has more than 100 lines or the total size of L/C is
* more than 10,000.
*
* Incoming Parameter:
* GOODS.DESC     - This will hold the info for TAG45
* DOCS.REQ       - This will hold the info. for TAG46
* CONDS.DESC     - This will hold the info. for TAG47
*
* Outgoing Parameters:
* SEQ1.TAG       - This will hold the sequence tag for MT700
* GOODS.DESC     - This will hold the info for TAG45A
* DOCS.REQ       - This will hold the info. for TAG46A
* CONDS.DESC     - This will hold the info. for TAG47A
* SEQ2.TAG       - This will hold the sequence tag for MT701
* ADD.GOODS      - This will hold the info for TAG45B
* ADD.DOCS       - This will hold the info. for TAG46B
* CONDS.DESC     - This will hold the info. for TAG47B
* RECVS.NO       - Holding receivers for Extending message
*-----------------------------------------------------------------
* MODIFICATION HISTORY
* --------------------
*
* 10/04/02 - CI_10001534
*            SWIFT MT700 & MT701, 720 & 721 Problem in Tags 45, 46, 47.
*
* 23/04/02 - CI_10001673
*            Map ADV.BK.CUSTNO, or ADV.THRU.CUSTNO, or BENE for MT720
*
* 15/04/03 - CI_10008332
*            SEQ problem in 700 in case of multiple 701s
*
* 22/07/03 - CI_10011027
*            Empty 721 generated.
*
* 27/08/03 - CI_10012028
*            711 delivery reference not getting generated.
*            jBASE compliant problem with EQU related stmts.
*
* 12/09/03 - CI_10012565
*            Additional Tags should have only 100 lines.
*
* 28/02/05 - CI_10027823
*            Tags 45,46,47 can contain 100 * 50 characters .
***********************************************************************
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_LC.COMMON
$INSERT I_F.LETTER.OF.CREDIT
$INSERT I_F.LC.TYPES
$INSERT I_LC.DEFINE.INCLUDE

      EQU THRESHOLD TO 2000
      EQU MAX.MSG.SIZE TO 10000
      EQU MAX.LINES TO 100
      EQU MAX.CHARS TO 65
      EQU LEN.TAG45 TO LEN(GOODS.DESC)
      EQU LEN.TAG46 TO LEN(DOCS.REQ)
      EQU LEN.TAG47 TO LEN(CONDS.DESC)

      GOSUB INITIALIZE
* CI_10027823 S
* Tags 45,46,47 can contain 100 lines and hence include 100th line also.
      IF MSG.SIZE <= MAX.MSG.SIZE AND LINES.TAG45 <= MAX.LINES AND LINES.TAG46 <= MAX.LINES AND LINES.TAG47 <= MAX.LINES THEN
* CI_10027823 E

         SEQ1.TAG = "1/1"
      END ELSE
         XVM = 1
         NO.OF.MSGS = 1
         GOSUB FORMAT.MAIN.SWIFT
         NO.OF.MSGS += INT(LINES.TAG45/MAX.LINES) + (MOD(LINES.TAG45,MAX.LINES) # 0)
         NO.OF.MSGS += INT(LINES.TAG46/MAX.LINES) + (MOD(LINES.TAG46,MAX.LINES) # 0)
         NO.OF.MSGS += INT(LINES.TAG47/MAX.LINES) + (MOD(LINES.TAG47,MAX.LINES) # 0)
         SEQ1.TAG = "1/":XVM             ; * CI_8332
         FOR I = 2 TO XVM                ; *CI_10001534 +
            SEQ2.TAG<1,I-1> = I:"/":XVM
            RECVS.NO<1,I-1> = CUST.NO
         NEXT I                          ; *CI_10001534 -
*         CONVERT '1' TO NO.OF.MSGS IN SEQ2.TAG
      END
      RETURN

FORMAT.MAIN.SWIFT:
      MT700.SIZE = LEN.TAG45 + THRESHOLD
      IF MT700.SIZE < MAX.MSG.SIZE AND LINES.TAG45 <= MAX.LINES THEN
         LINES.TAG45 = 0
      END ELSE
         MT700.SIZE = THRESHOLD
         MT701.STR = GOODS.DESC
         LINES = LINES.TAG45
         GOSUB UPDATE.EXTENDED.MSG
         ADD.GOODS = SWIFT.STR
         GOODS.DESC = ''
      END

      MT700.SIZE += LEN.TAG46
      IF LEN.TAG46 THEN                  ; * CI_10011027
* CI_10027823 S
* Tags 46 can contain 100 lines and hence include 100th line also.
         IF MT700.SIZE < MAX.MSG.SIZE AND LINES.TAG46 <= MAX.LINES THEN
* CI_10027823 E

            LINES.TAG46 = 0
         END ELSE
            MT701.STR = DOCS.REQ
            LINES = LINES.TAG46
            GOSUB UPDATE.EXTENDED.MSG
            ADD.DOCS = SWIFT.STR
            DOCS.REQ = ''
         END
      END                                ; * CI_10011027

      MT700.SIZE += LEN.TAG47
      IF LEN.TAG47 THEN                  ; * CI_10011027
* CI_10027823 S
* Tags 47 can contain 100 lines and hence include 100th line also.
         IF MT700.SIZE < MAX.MSG.SIZE AND LINES.TAG47 <= MAX.LINES THEN
* CI_10027823 E

            LINES.TAG47 = 0
         END ELSE
            MT701.CONDS = CONDS.DESC
            MT701.STR = CONDS.DESC
            LINES = LINES.TAG47
            GOSUB UPDATE.EXTENDED.MSG
            ADD.CONDS = SWIFT.STR
            CONDS.DESC = ''
         END
      END                                ; * CI_10011027
      RETURN

UPDATE.EXTENDED.MSG:
      XSM = 1
      STR.TAG = LOWER(MT701.STR)
      SWIFT.STR = ''
      LOOP
         ITEM = ''
         REMOVE ITEM FROM STR.TAG SETTING FLG1
      WHILE ITEM:FLG1 DO
         IF XSM LE MAX.LINES THEN        ; *G00220068
            SWIFT.STR<1,XVM,XSM> = ITEM  ; * CI_12565
            XSM += 1
         END
      REPEAT
      XVM += 1                           ; * Next Message
      RETURN

INITIALIZE:
      CUST.NO = ''                       ; *CI_10001534
      ADV.THRU.VAR = ''                  ; * CI_12028
      MSG.SIZE = LEN.TAG45 + LEN.TAG46 + LEN.TAG47 + THRESHOLD
      LINES.TAG45 = DCOUNT(GOODS.DESC, VM)
      LINES.TAG46 = DCOUNT(DOCS.REQ, VM)
      LINES.TAG47 = DCOUNT(CONDS.DESC, VM)
      ADV.THRU.VAR = ADV.THRU.ADD        ; * CI_12028
      BEGIN CASE
         CASE IS.IMPORT.EXPORT
            CUST.NO = ADVISING.ADD
         CASE R.NEW(TF.LC.PARENT.LC.NO)
            CUST.NO = ADVISING.ADD

            IF NOT(CUST.NO) THEN         ; *CI_10001673 +
               CUST.NO = ADV.THRU.ADD
            END
            IF NOT(CUST.NO) THEN
               CUST.NO = BENEFICIARY.ADD
            END                          ; *CI_10001673 -

         CASE ADV.THRU.VAR               ; * CI_12028
            CUST.NO = ADV.THRU.ADD
      END CASE
      RETURN

   END
