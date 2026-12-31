* Version PRD 1 23/02/87  CBM 7.3.8 24/02/87
*
*------------------------------------*
*
* I_F.CONTROL.ENQ.PH
* DJW Cahusac de Caux 06NOV1986
*
***************************************
* define Enquiry Phantom Control File *
*    file name is F.CONTROL.ENQ.PH    *
***************************************
*
      DIM CTRL.REC(17)
      MAT CTRL.REC = ''
*
      EQU PH.TOT TO CTRL.REC(1)
      EQU PH.ACT TO CTRL.REC(2)
      EQU ENQ.RUN.NBR TO CTRL.REC(3)
      EQU ENQ.NAMES TO CTRL.REC(4)
      EQU TD.START TO CTRL.REC(5)
      EQU TD.FIN TO CTRL.REC(6)
      EQU ENQ.STATUS TO CTRL.REC(7)
      EQU ENQ.MSGS TO CTRL.REC(8)
      EQU ENQ.PAGES TO CTRL.REC(9)
      EQU ENQ.VARS TO CTRL.REC(10)
      EQU ENQ.NOTIFY TO CTRL.REC(11)
      EQU ENQ.PH.USER TO CTRL.REC(12)
      EQU ENQ.COMO TO CTRL.REC(13)
      EQU ENQ.LEVEL TO CTRL.REC(14)
      EQU ENQ.SLCTN.NAMES TO CTRL.REC(15)
      EQU ENQ.OPERANDS TO CTRL.REC(16)
      EQU ENQ.DATA.LISTS TO CTRL.REC(17)
*
* where :
*
*   PH.TOT       total nbr of Phantoms permitted for this user
*                (i.e. the nbr for which job history is saved).
*   PH.ACT       nbr of Active Phantoms permitted at any one time.
*   ENQ.RUN.NBR  run number of the Last Phantom activated for this user.
*   ENQ.NAMES    (mv) Enquiry names of each Phantom enquiry.
*   TD.START     (mv) time & date of Phantom enquiry start.
*   TD.FIN       (mv) time & date of Phantom enquiry finished.
*   ENQ.STATUS   (mv) status of each Phantom enquiry where :-
*                      R = Running
*                      C = Completed
*                      A = Aborted by User
*   ENQ.MSGS     (mv) control message from User to each Phantom, where :-
*                      C = Continue processing
*                      S = Stop processing
*   ENQ.PAGES    (mv) nbr of Pages built by each Phantom enquiry.
*   ENQ.VARS     (mv) nbr of Variables saved from ENQ.SELECT for each
*                      Phantom enquiry.
*   ENQ.NOTIFY   (mv) notification message upon completion, where :
*                      Y = notify immediately
*                      N = never notify (user must check ctrl file).
*   ENQ.PH.USER  (mv) Phantom user nbr of active phantoms.
*   ENQ.COMO     (mv) file name of Phantom como's.
*   ENQ.LEVEL    (mv) Enquiry Level as saved from Phantom Enquiry.
*   ENQ.SLCTN.NAMES   (mv) enquiry selection fields
*   ENQ.OPERANDS      (mv) enquiry selection operands
*   ENQ.DATA.LISTS    (mv) enquiry selection data lists
*
*------------------------------------*
*
