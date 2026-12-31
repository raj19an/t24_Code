
    SUBROUTINE IF.EVENT.XML.BUILDER(eventData, eventXml, errorMessage)

*----------------------------------------------------------------------------------------
* This subroutine is responsible for building the XML representation of the Event out of the
* passed in event data. It is achieved by using jBC function DYNTOXML with a common XSL stylesheet.
* An example event data and its corresponding event XML is given at the defineStylesheet section.
*
* Parameters:
* ~~~~~~~~~~
* eventData    -> Event data which needs to be transformed to an Event XML (IN)
* eventXml     -> The transformed XML representation of the Event data (OUT)
* errorMessage -> Any error occured during the transformation (OUT)
*----------------------------------------------------------------------------------------

*** <region name= Inserts>
*** <desc>Inserts Region </desc>
    $INSERT I_COMMON
    $INSERT I_EQUATE
    INCLUDE JBC.h

*** </region>

*** <region name= Process>
*** <desc>Processing region </desc>

    GOSUB defineStylesheet ; *Defines the  stylesheet used for the transformation
    GOSUB getXmlBaseName ; *Returns the  xml base name from the flow name
    GOSUB formatEventData ; *Formats the event data input
    GOSUB buildEventXml ; *Builds the Event XML

*** </region>

    RETURN

*-----------------------------------------------------------------------------

*** <region name= defineStylesheet>
defineStylesheet:
*** <desc>Defines the  stylesheet used for the transformation </desc>
*
* A common stylesheet defined here is used to transfrom the Event Data structure to Event XML.
* Given below is an example event data and the transformed Event XML after applying the stylesheet.
*
* Input Event Data:
* ~~~~~~~~~~~~~~~~~
*
*    eventData = ""
*    eventData<1> = 'AccountDebitNotification'

*    eventData<2,1> = 'CustomerId'
*    eventData<2,2> = 'xs:string'
*    eventData<2,3> = 'false'
*    eventData<2,4> = '3623454'
*
*    eventData<3,1> = 'CustomerName'
*    eventData<3,2> = 'xs:string'
*    eventData<3,3> = 'false'
*    eventData<3,4> = 'Dell Computers'
*
*    eventData<4,1> = 'AccountRef'
*    eventData<4,2> = 'xs:string'
*    eventData<4,3> = 'false'
*    eventData<4,4> = '236353245'
*
*    eventData<5,1> = 'Currency'
*    eventData<5,2> = 'xs:string'
*    eventData<5,3> = 'false'
*    eventData<5,4> = 'GBP'
*
*    eventData<6,1> = 'Amount'
*    eventData<6,2> = 'xs:decimal'
*    eventData<6,3> = 'false'
*    eventData<6,4> = '1000'

* Transformed Event XML:
* ~~~~~~~~~~~~~~~~~~~~~~
*
*	<?xml version="1.0" encoding="UTF-8"?>
*	<AccountDebitNotification xmlns:xs="http://www.w3.org/2001/XMLSchema-instance">
*		<CustomerId type="xs:string" collection="false">
*			<value>3623454</value>
*		</CustomerId>
*		<CustomerName type="xs:string" collection="false">
*			<value>Dell Computers</value>
*		</CustomerName>
*		<AccountRef type="xs:string" collection="false">
*			<value>236353245</value>
*		</AccountRef>
*		<Currency type="xs:string" collection="false">
*			<value>GBP</value>
*		</Currency>
*		<Amount type="xs:decimal" collection="false">
*			<value>1000</value>
*		</Amount>
*	</AccountDebitNotification>
*
*----------------------------------------------------------------------------------------------

    stylesheet = '<?xml version="1.0"?>'
    stylesheet:= '<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" version="1.0">'
    stylesheet:= '<xsl:template match="/">'
    stylesheet:= '<xsl:element name="{/array/data[@attribute=1]}">'
    stylesheet:= '<xsl:attribute name="xmlns:xs">'
    stylesheet:= '<xsl:value-of select="':"'http://www.w3.org/2001/XMLSchema-instance'":'"/>'
    stylesheet:= '</xsl:attribute>'
    stylesheet:= '<xsl:for-each select="/array/data">'
    stylesheet:= '<xsl:variable name="field-position" select="position()"/>'
    stylesheet:= '<xsl:if test="$field-position > 1 and /array/data[@attribute = $field-position]">'
    stylesheet:= '<xsl:element name="{/array/data[@attribute=$field-position][@value=1]}">'
    stylesheet:= '<xsl:attribute name="type">'
    stylesheet:= '<xsl:value-of select="/array/data[@attribute=$field-position][@value=2]"/>'
    stylesheet:= '</xsl:attribute>'
    stylesheet:= '<xsl:attribute name="collection">'
    stylesheet:= '<xsl:value-of select="/array/data[@attribute=$field-position][@value=3]"/>'
    stylesheet:= '</xsl:attribute>'
    stylesheet:= '<xsl:for-each select="/array/data[@attribute=$field-position][@value=4]/@subvalue">'
    stylesheet:= '<xsl:variable name="value-position" select="position()"/>'
    stylesheet:= '<xsl:element name="value">'
    stylesheet:= '<xsl:value-of select="/array/data[@attribute=$field-position][@value=4][@subvalue=$value-position]"/>'
    stylesheet:= '</xsl:element>'
    stylesheet:= '</xsl:for-each>'
    stylesheet:= '</xsl:element>'
    stylesheet:= '</xsl:if>'
    stylesheet:= '</xsl:for-each>'
    stylesheet:= '</xsl:element>'
    stylesheet:= '</xsl:template>'
    stylesheet:= '</xsl:stylesheet>'

    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= formatEventData>
formatEventData:
*** <desc>Formats the event data input </desc>

* Format the data type to prefix with xs:
    eventDataSize = DCOUNT(eventData, FM)
    dataTypePos = 2
    dataTypePrefix = 'xs:'
    FOR eventDataPos = 2 TO eventDataSize
        dataType = eventData<eventDataPos,dataTypePos>
        eventData<eventDataPos,dataTypePos> = dataTypePrefix:dataType
    NEXT

    RETURN

*** </region>

*-----------------------------------------------------------------------------

*** <region name= buildEventXml>
buildEventXml:
*** <desc>Builds the Event XML </desc>

    result = ""
    eventXml = DYNTOXML(eventData, stylesheet, result)
    IF result NE 0 THEN
        errorMessage = "Error creating Event XML: [Result=":result:"] [Message=":eventXml:"] [Input=":eventData:"]"
        eventXml = ""
    END

    RETURN
*** </region>

*-----------------------------------------------------------------------------

*** <region name= getXmlBaseName>
getXmlBaseName:
*** <desc>Returns the xml base name from the flow name </desc>

    xmlBaseName = eventData<1>
    CONVERT '-' TO '_' IN xmlBaseName
    eventData<1> = xmlBaseName

    RETURN
*** </region>

END


