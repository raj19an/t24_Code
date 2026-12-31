* Version 1 13/04/00  GLOBUS Release No. 200511 31/10/05
*-----------------------------------------------------------------------------
* <Rating>-6</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.GC.ACTIVE.COB(ID.EB.GC.ACTIVE)
*-----------------------------------------------------------------------------
* Mutli-threaded Close of Business routine
* For each EB.GC.ACTIVE record on file this routine will
* Count the number of constraints records setup for that application.
*-----------------------------------------------------------------------------
* Modification History:
*
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.EB.GC.ACTIVE
$INSERT I_EB.GC.ACTIVE.COB.COMMON
*-----------------------------------------------------------------------------
* Perform the transaction/contract processing in this routine. All files & standard
* variables should be setup in XX.EOD.LOAD and passed using the named common I_XX.EOD.COMMON
      R.EB.GC.ACTIVE = ''
      YERR = ''
* Lock the record to prevent other processes updating this one.
      CALL F.READU(FN.EB.GC.ACTIVE,ID.EB.GC.ACTIVE,R.EB.GC.ACTIVE,F.EB.GC.ACTIVE,YERR,"")

* EB.GC.CONST.LIST is a common variable holding the list of all EB.GC.CONSTRAINTS
* throught this process

      CONSTRAINT.LIST = EB.GC.CONST.LIST
      ID.EB.GC.CONSTRAINT = ""
      IF NOT(YERR) THEN
*Find out how many constriants exist for the given EB.GC.ACTIVE record.
         NO.CONSTRAINTS = 0
         LOOP
            REMOVE ID.EB.GC.CONSTRAINT FROM CONSTRAINT.LIST SETTING CONST.MARK
         WHILE ID.EB.GC.CONSTRAINT : CONST.MARK
            IF FIELD(ID.EB.GC.CONSTRAINT,"/",1) EQ ID.EB.GC.ACTIVE THEN
               NO.CONSTRAINTS += 1
            END
         REPEAT

*Update and write the record.
         R.EB.GC.ACTIVE<EB.GCA.CONSTRAINT.COUNT> = NO.CONSTRAINTS + 0
         CALL F.WRITE(FN.EB.GC.ACTIVE,ID.EB.GC.ACTIVE,R.EB.GC.ACTIVE)
      END

      RETURN
