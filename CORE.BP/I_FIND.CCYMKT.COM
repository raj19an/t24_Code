* Version 1 06/09/90  GLOBUS Release No. G13.1.00 31/10/02
* Version 9.1.0A released on 29/09/89
************************************
*  COMMON VARIABLES FOR FINF.CCY.MKT
***********************************
*   COM/CCYMKT/
     COMMON /CCYMKT/ C$DFLT.CCY.MKT,
     C$DFLT.MVMT,
     C$DFLT.USED.FLAG,
     C$MVMT.ID,
     C$MVMT.CCY.MKT,
     C$MVMT.USED.FLAG

