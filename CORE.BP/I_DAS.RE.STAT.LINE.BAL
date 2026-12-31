*-----------------------------------------------------------------------------
* Insert for RE.STAT.LINE.BAL Data Access Service.
* ----------------------------------------------------------------------------
* Defines the named queries that can be issued against the RE.STAT.LINE.BAL table.
* For the implementation of these queries, refer to DAS.RE.STAT.LINE.BAL
*-----------------------------------------------------------------------------
* Modification History:
*
* 01/03/07 - BG_100013185
*            Creation.
* 09/03/07 - EN_10003256
*            Added dasReStatLineBalForReJournalWork
*            Added dasReStatLineBalBuildClosingBalanceByReportline
* 10/19/08 - BG_100020360
*           Added dasReStatLineBalForeEqPeriodEndPlReportWork
*
* 01/03/2010 - DEFECT 24764 / TASK 25641
*              Performance problem in the job
*              Select line cont by company id. 
*
* 25/03/10 - Defect-20041/Task-33932
*            Added dasReStatLineBalEnqSel
*-----------------------------------------------------------------------------
*
    EQU dasReStatLineBalIdLike TO 1
    EQU dasReStatLineBalForReJournalWork TO 2
    EQU dasReStatLineBalForEBuildPlReportWork TO 3
    EQU dasReStatLineBalBuildClosingBalanceByReportline TO 4
    EQU dasReStatLineBalForeEqPeriodEndPlReportWork TO 5
    EQU dasReStatLineBalByCompanyId TO 6
    EQU dasReStatLineBalEnqSel TO 7

