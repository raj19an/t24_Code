* Version 3 02/06/00  GLOBUS Release No. G11.0.00 29/06/00
*-----------------------------------------------------------------------------
* <Rating>-16</Rating>
*-----------------------------------------------------------------------------
      SUBROUTINE EB.GET.BROWSER.TOOL(BROWSER.TOOLS.ID, R.BROWSER.TOOLS, ER)
*-----------------------------------------------------------------------------
* Program Description
*
* A wrapper program to CACHE.READ a BROWSER.TOOLS record. Required to remove
* any value marks from the ITEM field before returning the record.
*-----------------------------------------------------------------------------
* Modification History :
*
* 12/05/2006 - BG_100011367
*              Created to filter out value markers from ITEM field.
* 22/02/2007 - BG_100013114
*              Added check for R.BROWSER.TOOLS. Previously returned record
*              with just VM's in it.
*-----------------------------------------------------------------------------
$INSERT I_COMMON
$INSERT I_EQUATE
$INSERT I_F.BROWSER.TOOLS
*-----------------------------------------------------------------------------

      GOSUB INITIALISE
* cache read the record
      CALL CACHE.READ(FN.BROWSER.TOOLS, BROWSER.TOOLS.ID, R.BROWSER.TOOLS, ER)
* check to see if R.BROWSER.TOOLS actually has a value ..
      IF R.BROWSER.TOOLS THEN ; * BG_100013114 S
* remove any value marks.
         R.BROWSER.TOOLS<BRTL.ITEM> = CONVERT(VM, '', R.BROWSER.TOOLS<BRTL.ITEM>)
      END ; * BG_100013114 E
* job done!
      RETURN

*-----------------------------------------------------------------------------
INITIALISE:
      FN.BROWSER.TOOLS = 'F.BROWSER.TOOLS'
      RETURN

*-----------------------------------------------------------------------------
*
   END

