* Version 14 27/02/01  GLOBUS Release No. 200508 30/06/05
*-----------------------------------------------------------------------------
* <Rating>0</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE DE.O.PRINT.SWIFT(V$DATA,OUTPUT.KEY)
*
* DE.O.PRINT.SWIFT - This program is for testing purposes only and will
* print an image of a SWIFT message.  It is called from DE.O.FORMAT.SWIFT
* .MESSAGE (the outward SWIFT formatting module)
*
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_DEOCOM
*PRINTER ON
* HEADING OUTPUT.KEY:CHAR(010):CHAR(013)
      OUTPUT = V$DATA[3,20000]
      CR = CHARX(013)
      LF = CHARX(010)
      V$SPACE = " "
      CONVERT CR TO V$SPACE IN OUTPUT
      CONVERT LF TO FM IN OUTPUT
      FOR X = 1 TO COUNT(OUTPUT,FM) + 1
         PRINT OUTPUT<X>
      NEXT
      PRINTER OFF
      RETURN
   END
