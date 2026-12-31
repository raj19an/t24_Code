*-----------------------------------------------------------------------------
* <Rating>3110</Rating>
*-----------------------------------------------------------------------------
    SUBROUTINE EB.GEN.COND.BUILD
***************************************************
* Modification.Description:
* 24/05/04 - EN_10002237
*           New routine contains all the common
*           validation pertaining to the XX.gen.cond
*           introduced during the redesigning of the
*           condition.priority
* 03/07/04 - BG_100007036
*            XX.GEN.COND.PRTY file are updated properly
*
* 29/09/04 - BG_100007339
*            The Deletion Of Multi Value Set Is Not Working. The problem
*            it uses its own code to delete multivalue rather then calling
*            the generic program MULTIVALUE.PROCESS.This processing is
*            done in check fields which gets repeated at the time of
*            cross val also in creates incorrect deletion of Multi values.
*            This needs to be moved to happen only at the time of crossval.
* 22/12/04 - CI_10025779
*               Related to the previous pif.
*
* 25/01/05 - CI_10026723
*               Tax gen condition not validating for duplicate conditions
*
* 01/03/05 - BG_100008235
*               Regrouping of accounts.
* 13/05/05- EN_2512
*           Call sort of the GEN.COND.PRTY files to ensure that
*           default records are placed at the end.
*
* 17/05/05 - CI_10030283
*            Changes in XX.GEN.CONDITION records does not hit the
*            file FN.XX.GEN.PRTY.CHG.
*            Ref: HD0505681
*
* 09/09/05 - CI_10034754
*            Do not build dated xx.cond.prty file when authorising
*            a dated condition.priority record as these will be build
*            when the respective xx.gen.conditions are input.
*
* 02/12/05 - CI_10037027
*            In case of default condition system does not allow to commit during
*            Revisit.
*
* 17/03/06 - CI_10039809
*            Code changes made such that correct tax type is taken in CUSTOMER.CHARGE
*            based on the group defined
*
* 31/03/08 - CI_10054469
*            System allows duplicate records to be inputted in XX.GEN.CONDITION records
*            since the default GEN.COND.PRTY is not getting cleared.
*
* 15/04/10 - Task : 40810
*            Null and white space are not same. So in the IF condition null is used
*
*****************************************************************************************
    $INSERT I_COMMON
    $INSERT I_EQUATE
    $INSERT I_F.XX.GEN.CONDITION
    $INSERT I_GEN.COND.PRTY.COMMON
****************************************************
* This Routine updates /creates/ deletes XX.GEN.COND.PRTY
* file whenever the XX.GEN.CONDITION records are modofied/
* new XX.GEN.CONDITION records are created
*
* This routine will be passed with any of the MODES listed:
* '' - when new values are input/setup in the exsiting
*      xx.gen.condiiton ,checks for duplicate values/condiitons
* X - authorisation of new XX.GEN.CONDITION record.
* R - reversal of XX.GEN.CONDITION

****************************************************************
* Condition priority changeable at customer level - Under this
* enhancement XX.GEN.CONDITION ids can have a future date with
* group no. For XX.GEN.CONDITION ids with a date
* 1) strip the date part & carryout the existing processing with
*    group id.
* 2) id of XX.GEN.COND.PRTY file will be appended with date.
*
*****************************************************************

    DATE.PART = ''
    SAVE.ID.NEW = ''
    PRTY.KEY = ''

    IF INDEX(ID.NEW,'-',2) THEN         ;* for tax gen condition with date
        SAVE.ID.NEW = ID.NEW
        SAVE.COMI = COMI
        ID.NEW = FIELD(ID.NEW,'-',1,2)
        DATE.PART = FIELD(SAVE.ID.NEW,'-',3)
    END ELSE        ;* for other gen conditions & tax gen condition with out date
        IF INDEX(ID.NEW,'-',1) THEN
            SAVE.ID.NEW = ID.NEW
            SAVE.COMI = COMI
            IF FIELD(APPLICATION,'.',1) = 'TAX' THEN
                ID.NEW = FIELD(ID.NEW,'-',1,2)
                DATE.PART = ''
            END ELSE
                ID.NEW = FIELD(ID.NEW,'-',1)
                DATE.PART = FIELD(SAVE.ID.NEW,'-',2)
            END
        END
    END

*****************************************************************

    BEGIN CASE
            *

        CASE MODE = "X"

            * When new XX.GEN.CONDITION record is setup.
            * XX.GEN.COND.PRTY file would not be available with this id
            * Need to update the new condition in the default XX.GEN.COND.PRTY
            *
            * Build xx.gen.cond.prty files only when xx.gen.conditions are input/modified
            *
            IF APPLICATION <> 'CONDITION.PRIORITY' THEN
                AF  = EB.XX.VALUE
                YCOUNT = DCOUNT(R.NEW(EB.XX.ITEM),VM)
                AS.COUNT = DCOUNT(R.NEW(EB.XX.ITEM)<1,1>,SM)
                FOR AV = 1 TO YCOUNT
                    YGCP.KEY = ''
                    YGCP.KEY = R.NEW(AF)<1,AV,1>
                    IF YGCP.KEY = '' THEN
                        YGCP.KEY = "}"
                    END
                    IF DATE.PART THEN
                        YGCP.KEY:= '-':DATE.PART
                    END
                    CALL F.READU(FN.XX.GEN.COND.PRTY,YGCP.KEY,YR.GCP,FV.XX.GEN.COND.PRTY,YREAD.ERR,"")
                    IF YREAD.ERR THEN
                        YR.GCP = ""
                    END
                    ADD.VAL = ''
                    FOR AS = 2 TO AS.COUNT
                        VAL.TO.ADD = R.NEW(AF)<1,AV,AS>
                        IF NOT(VAL.TO.ADD) THEN
                            VAL.TO.ADD = "}"
                        END
                        ADD.VAL<1,-1>= VAL.TO.ADD
                    NEXT AS
                    ADD.VAL<1,-1> = ID.NEW
                    YR.GCP<-1> = ADD.VAL
                    CALL F.WRITE(FN.XX.GEN.COND.PRTY, YGCP.KEY,YR.GCP)

                    CALL SORT.GEN.COND.PRTY(FN.XX.GEN.COND.PRTY,YGCP.KEY,FV.XX.GEN.COND.PRTY)

                    * Need to update XX.GEN.PRTY.CHG file with the prty key (first condition as per CP)
                    * with value alone (No need for date part)
                    PRTY.KEY = YGCP.KEY
                    IF INDEX(YGCP.KEY,'-',1) THEN
                        PRTY.KEY = FIELD(YGCP.KEY,'-',1)
                    END
                    YCHG.KEY<-1> = PRTY.KEY

                NEXT AV
            END


        CASE MODE = "U"
            * When a existiing XX.GEN.CONDITION record is amended.
            * ex - category changes from 1000 -> 1001 . This updation
            *  has to be effected in existing XX.GEN.COND.PRTY record.
            *
            IF APPLICATION <> 'CONDITION.PRIORITY' THEN
                AF = EB.XX.VALUE
                AV =1 ; AS = 1
                YCOUNT = COUNT(R.OLD(EB.XX.ITEM),VM)+1
                FOR YOLD.AV = 1 TO YCOUNT
                    YGCP.KEY = ''
                    YGCP.KEY = R.OLD(AF)<1,YOLD.AV,AS> ; YR.GCP = ""
                    IF YGCP.KEY = '' THEN
                        YGCP.KEY = "}"
                    END
                    IF DATE.PART THEN
                        YGCP.KEY:= '-':DATE.PART
                    END
                    YREAD.ERR = " "
                    YCON.COUNT = DCOUNT(R.OLD(EB.XX.ITEM)<1,AV>,SM)
                    CALL F.READU(FN.XX.GEN.COND.PRTY,YGCP.KEY,YR.GCP,FV.XX.GEN.COND.PRTY,YREAD.ERR,"")
                    IF YR.GCP <> "" THEN
                        YGCP.AF = COUNT(YR.GCP,FM)+1
                        FOR YAF = 1 TO YGCP.AF
                            IF YR.GCP<YAF,YCON.COUNT> = ID.NEW THEN
                                YR.GCP = DELETE(YR.GCP,YAF,0,0)
                                YAF = YAF-1
                                YGCP.AF = YGCP.AF-1
                            END
                        NEXT YAF
                        IF YR.GCP <> "" THEN
                            CALL F.WRITE(FN.XX.GEN.COND.PRTY,YGCP.KEY,YR.GCP)
                        END ELSE
                            CALL F.DELETE(FN.XX.GEN.COND.PRTY,YGCP.KEY)
                        END
                        CALL SORT.GEN.COND.PRTY(FN.XX.GEN.COND.PRTY,YGCP.KEY,FV.XX.GEN.COND.PRTY)
                        * Need to update XX.GEN.PRTY.CHG file with the prty key (first condition as per CP)
                        * with value alone (No need for date part)
                        PRTY.KEY = YGCP.KEY
                        IF INDEX(YGCP.KEY,'-',1) THEN
                            PRTY.KEY = FIELD(YGCP.KEY,'-',1)
                        END
                        YCHG.KEY<-1> = PRTY.KEY
                    END
                NEXT YOLD.AV
            END
            *
        CASE MODE = "D"
            AF  = EB.XX.VALUE
            YCOUNT = COUNT(R.NEW(EB.XX.ITEM),VM)+1
            FOR AV = 1 TO YCOUNT
                AS =1
                YCON.COUNT = COUNT(R.NEW(EB.XX.ITEM)<1,AV>,SM)+1
                YGCP.KEY = ''
                YGCP.KEY = R.NEW(AF)<1,AV,AS> ; YR.GCP = ""
                IF YGCP.KEY = '' THEN
                    YGCP.KEY = "}"
                END
                IF DATE.PART THEN
                    YGCP.KEY:= '-':DATE.PART
                END
                YREAD.ERR = " "
                CALL F.READU(FN.XX.GEN.COND.PRTY,YGCP.KEY,YR.GCP,FV.XX.GEN.COND.PRTY,YREAD.ERR,"")
                IF YREAD.ERR THEN
                    YR.GCP=""
                END
                IF YR.GCP <> "" THEN
                    YGCP.AF = COUNT(YR.GCP,FM)+1
                    FOR YAF = 1 TO YGCP.AF
                        IF YR.GCP<YAF,YCON.COUNT> = ID.NEW THEN
                            YR.GCP = DELETE(YR.GCP,YAF,0,0)
                            YAF = YAF-1
                            YGCP.AF = YGCP.AF-1
                        END
                    NEXT YAF
                    IF YR.GCP <> "" THEN
                        CALL F.WRITE(FN.XX.GEN.COND.PRTY,YGCP.KEY,YR.GCP)
                    END ELSE
                        CALL F.DELETE(FN.XX.GEN.COND.PRTY,YGCP.KEY)
                    END
                    * Need to update XX.GEN.PRTY.CHG file with the prty key (first condition as per CP)
                    * with value alone (No need for date part)
                    PRTY.KEY = YGCP.KEY
                    IF INDEX(YGCP.KEY,'-',1) THEN
                        PRTY.KEY = FIELD(YGCP.KEY,'-',1)
                    END
                    YCHG.KEY<-1> = PRTY.KEY
                END
            NEXT AV

        CASE OTHERWISE
            AF = EB.XX.MULTIVALUE
            *
            * Check MESSAGE is AUT instead of VAL as the deletion process is to
            * be carried out only at auth stage.
            *
            IF R.NEW(EB.XX.MULTIVALUE)[1,1] ='D'  AND MESSAGE = 'AUT' THEN
                SAVE.COMI = COMI
                COMI = R.NEW(EB.XX.MULTIVALUE)
                CALL MULTIVALUE.PROCESS
                COMI=SAVE.COMI
                R.NEW(EB.XX.MULTIVALUE) = ''
                *
                IF E THEN
                    ETEXT = E;CALL STORE.END.ERROR;RETURN
                END
            END
            *
*************************************************************
            * The below code checks for duplicate conditions with the same
            * gen condition

            AF  = EB.XX.VALUE
            AV =1
            YCON.COUNT = COUNT(R.NEW(EB.XX.ITEM)<1,AV>,SM)+1
            YCOUNT = COUNT(R.NEW(EB.XX.ITEM),VM)+1
            FOR AV = 1 TO YCOUNT
                FOR AV2 = AV+1 TO YCOUNT
                    MATCH.COUNT = 0
                    YFIELD = 0
                    LOOP UNTIL YFIELD = YCON.COUNT
                        AS = YFIELD+1
                        IF R.NEW(AF)<1,AV,AS> = R.NEW(AF)<1,AV2,AS> THEN
                            MATCH.COUNT = MATCH.COUNT+1
                        END
                        YFIELD = YFIELD+1
                    REPEAT
                    IF MATCH.COUNT = YCON.COUNT THEN
                        ETEXT ="AC.AGC.DUP.CONDS" ; CALL STORE.END.ERROR
                    END
                NEXT AV2
            NEXT AV

*******************************************************
            * The below code checks for duplicate gen conditions with the
            * already existing gen condition records

            AF  = EB.XX.VALUE
            AS = 1
            FOR AV = 1 TO YCOUNT
                YGCP.KEY = ''
                YGCP.KEY = R.NEW(AF)<1,AV,AS> ; YR.GCP = ""
                IF YGCP.KEY = '' THEN
                    YGCP.KEY = "}"
                END
                IF DATE.PART THEN
                    YGCP.KEY:= '-':DATE.PART
                END
                YREAD.ERR = ""
                CALL F.READ(FN.XX.GEN.COND.PRTY,YGCP.KEY,YR.GCP,FV.XX.GEN.COND.PRTY,YREAD.ERR)
                IF YREAD.ERR THEN
                    YR.GCP = ""
                END
                IF YR.GCP <>"" THEN
                    YPR.COUNT = COUNT(YR.GCP,FM)+1
                    FOR PR.AF = 1 TO YPR.COUNT
                        YFIELD = 1
                        MATCH.COUNT = 0
                        LOOP UNTIL YFIELD > YCON.COUNT-1
                            YCOMPARE.FIELD = ''
                            YCOMPARE.FIELD = R.NEW(AF)<1,AV,YFIELD+1>
                            IF NOT(YCOMPARE.FIELD) THEN
                                YCOMPARE.FIELD = "}"
                            END
                            IF YCOMPARE.FIELD = YR.GCP<PR.AF,YFIELD> THEN
                                MATCH.COUNT = MATCH.COUNT+1
                            END
                            YFIELD = YFIELD+1
                        REPEAT

                        IF MATCH.COUNT = YCON.COUNT-1 THEN      ;* same conditions exists.

                            * For tax.gen.condition , same conditions can be allowed under differnt tax types.

                            IF FIELD(FN.XX.GEN.COND.PRTY,'.',2,1) EQ "TAX" THEN     ;* tax.gen.condition
                                TAX.TYPE = FIELD(ID.NEW,"-",1)
                                TAX.GRP = FIELD(ID.NEW,"-",2)
                                TAX.TYPE2 = FIELD(YR.GCP<PR.AF,YFIELD>,"-",1)
                                TAX.GRP2 = FIELD(YR.GCP<PR.AF,YFIELD>,"-",2)
                                IF TAX.TYPE EQ TAX.TYPE2 AND TAX.GRP NE TAX.GRP2 THEN
                                    ETEXT ="ST.TGC.CONDS.EXIST" ; CALL STORE.END.ERROR
                                END
                            END ELSE        ;* other gen.conditions
                                IF ID.NEW <> YR.GCP<PR.AF,YFIELD> THEN
                                    IF INDEX(ID.NEW,'-',1) THEN
                                        GET.DATE = FIELD(ID.NEW,'-',2)
                                        IF GET.DATE = FIELD(YR.GCP<PR.AF,YFIELD>,'-',2) THEN
                                            ETEXT ="AC.AGC.CONDS.EXIST" ; CALL STORE.END.ERROR
                                        END ELSE
                                            IF NOT(INDEX(YR.GCP<PR.AF,YFIELD>,'-',1)) THEN
                                                ETEXT = "AC.AGC.CONDS.EXIST" ; CALL STORE.END.ERROR
                                            END ELSE
                                                IF FIELD(ID.NEW,'-',1)<> FIELD(YR.GCP<PR.AF,YFIELD>,'-',1) THEN
                                                    ETEXT = "AC.AGC.CONDS.EXIST" ; CALL STORE.END.ERROR
                                                END
                                            END
                                        END
                                    END ELSE
                                        ETEXT ="AC.AGC.CONDS.EXIST" ; CALL STORE.END.ERROR
                                    END
                                END
                            END
                        END
                    NEXT PR.AF
                END
            NEXT AV
    END CASE

    IF SAVE.ID.NEW THEN  ID.NEW = SAVE.ID.NEW     ;* restore id.new back

    RETURN
***************************************************************
    END
