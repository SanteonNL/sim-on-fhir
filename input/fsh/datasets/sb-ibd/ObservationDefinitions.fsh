// =====================================================================
// datasets/sb-ibd/ObservationDefinitions.fsh
// The measurements that only sb-ibd uses. A measurement that a second dataset
// needs moves to input/fsh/definitions/ObservationDefinitions.fsh; the generator
// warns when that is due. Aliases: input/fsh/definitions/Aliases.fsh.
// =====================================================================

Instance: od-calprotectin
InstanceOf: ObservationDefinition
Usage: #definition
Title: "Calprotectine (feces)"
Description: "Faecal calprotectin, numeric result in microgram per gram."
* category = $ObsCategory#laboratory
* code = $LOINC#38445-3 "Calprotectin [Mass/volume] in Stool"
* preferredReportName = "Calprotectine (feces)"
* permittedDataType = #Quantity
* quantitativeDetails.unit = $UCUM#ug/g "microgram per gram"
