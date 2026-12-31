*                             I_DAS.LIMIT.DAILY.OS                                   *
*                                                                              *
*------------------------------------------------------------------------------*
* Modifications:
* -------------
* 22 NOV 06 - EN_10003124
*             Created.
*
* 17 FEB 10 - DEFECT-19986 / TASK-22567
*             Add a new option for sorted select of Ids.
*
* 06/04/10 - Defect - 33052
*             Replace 'EXECUTE' statements with DAS
*
*-------------------------------------------------------------------------------

    EQU DAS.LIMIT.DAILY.OS$ID.LIKE TO 1
    EQU DAS.LIMIT.DAILY.OS$SORTBYID TO 2
    EQU DAS.LIMIT.DAILY.OS$ID.LIKE.CREDIT.LINE TO 3
