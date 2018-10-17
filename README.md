# FEMA

### FEMA data description (DisasterDeclerationsSummaries.csv)

| Name | Title | Type | Description |
|---|---|---|---|
|disasterNumber | Disaster Number | number | Sequentially assigned number used to designate an event or incident declared as a disaster.|
| ihProgramDeclared | IH Program Declared | boolean | Denotes whether the Individuals and Households program was declared for this disaster.|
| iaProgramDeclared | IA Program Declared | boolean | Denotes whether the Individual Assistance program was declared for this disaster. |
| paProgramDeclared | PA Program Declared | boolean | Denotes whether the Public Assistance program was declared for this disaster. |
| hmProgramDeclared | HM Program Declared | boolean | Denotes whether the Hazard Mitigation program was declared for this disaster. |
| state | State | string | The name or phrase describing the U.S. state, district, or territory. |
| declarationDate | Declaration Date | date | Date the disaster was declared. | 
| disasterType | Disaster Type | string | Two character code that defines if this is a major disaster, fire management or emergency declaration. |
| incidentType | Incident Type | string	| Type of incident such as fire or flood. The incident type will affect the types of assistance available. |
| title | Title | string | Title for the disaster. |
| incidentBeginDate | Incident Begin Date | date | Date the incident itself began. |
| incidentEndDate | Incident End Date |	date | Date the incident itself ended. |
| disasterCloseOutDate | Disaster Close Out Date | date | Date all financial transactions for all programs are completed. |
| placeCode | Place Code | string | A unique code system FEMA uses internally to recognize locations that takes the numbers “99” + the 3-digit county FIPS code. There are some declared locations that don’t have recognized FIPS county codes in which case we assigned a unique identifier. | 
| declaredCountyArea | Declared County Area | string | The name or phrase describing the U.S. county that was included in the declaration. | 
| lastRefresh | Last Refresh | date | Date the record was last updated in the API data store | 
| hash | Hash  | string	| MD5 Hash of the fields and values of the record | 
| id | ID | string | Unique ID assigned to the record |