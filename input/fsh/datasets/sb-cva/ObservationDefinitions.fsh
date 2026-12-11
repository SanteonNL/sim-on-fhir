// =====================================================================
// datasets/sb-cva/ObservationDefinitions.fsh
// The measurements that only sb-cva uses. A measurement that a second dataset
// needs moves to input/fsh/definitions/ObservationDefinitions.fsh; the generator
// warns when that is due. Aliases: input/fsh/definitions/Aliases.fsh.
// =====================================================================

Instance: od-nihss-total
InstanceOf: ObservationDefinition
Usage: #definition
Title: "NIHSS totaalscore"
Description: "Total score of the NIH Stroke Scale (0-42), a score without unit."
* category = $ObsCategory#survey
* code = $LOINC#72089-6 "Total score [NIH Stroke Scale]"
* preferredReportName = "NIHSS totaalscore"
* permittedDataType = #Quantity
* quantitativeDetails.unit = $UCUM#{score} "{score}"

Instance: od-bevinding-betreffende-eten-voeding-en-of
InstanceOf: ObservationDefinition
Usage: #definition
Title: "bevinding betreffende eten, voeding en/of drinken"
Description: "[INVULLEN] Added with _codeUI.py."
* category = $ObsCategory#vital-signs
* code = $SCT#116336009 "bevinding betreffende eten, voeding en/of drinken"
* preferredReportName = "bevinding betreffende eten, voeding en/of drinken"
* permittedDataType = #CodeableConcept
