* Version 3 25/05/01  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>-1</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE RG.S.LIMIT.ACCOUNT.OS(LIMIT.IDS,ACCOUNT.OSS)
*
*     REPGEN LIMIT ACCOUNT O/S
*     ========================
*
*     RepGen subroutine to return total o/s belonging to accounts under
*     LIMIT IDS (returned in ACCOUNT OSS).
*
$INSERT I_EQUATE
$INSERT I_COMMON
$INSERT I_F.LIMIT
*
      F.LIMIT='' ; CALL OPF('F.LIMIT',F.LIMIT)
      DIM LIMIT(LI.AUDIT.DATE.TIME)
*
*=====MAIN CONTROL========================================================
*
      ACCOUNT.OSS=''
      LOOP
         REMOVE LIMIT.ID FROM LIMIT.IDS SETTING LIMIT.ID.REMOVE
         ACCOUNT.OS=0
         MATREAD LIMIT FROM F.LIMIT,LIMIT.ID THEN
            CALL LIMIT.GET.ACC.BALS(MAT LIMIT,'','',ACCOUNT.OS)
         END
         ACCOUNT.OSS:=ACCOUNT.OS
      WHILE LIMIT.ID.REMOVE DO
         ACCOUNT.OSS:=CHARX(256-LIMIT.ID.REMOVE)
      REPEAT
      LIMIT.IDS=LIMIT.IDS
      RETURN
   END
