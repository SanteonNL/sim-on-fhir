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
* code = $LOINC#38445-3 "Calprotectin [Mass/mass] in Stool"
* preferredReportName = "Calprotectine (feces)"
* permittedDataType = #Quantity
* quantitativeDetails.unit = $UCUM#ug/g "microgram per gram"

// --- coded result from a local value set (illustrative) ----------------
Instance: od-feces-consistency
InstanceOf: ObservationDefinition
Usage: #definition
Title: "Consistentie van feces"
Description: "Consistency of the stool; the answer is a code from the local value set FecesConsistentieSan."
* category = $ObsCategory#exam
* code = $SCT#249618009 "consistentie van feces"
* preferredReportName = "Consistentie van feces"
* permittedDataType = #CodeableConcept
// A ValueSet of this repository is referenced by its id (not by a canonical URL).
* validCodedValueSet.reference = "ValueSet/feces-consistentie-san"

Instance: od-astma
InstanceOf: ObservationDefinition
Usage: #definition
Title: "astma"
Description: "[INVULLEN] Added with _codeUI.py."
* code = $SCT#195967001 "astma"
* preferredReportName = "astma"
* permittedDataType = #CodeableConcept
* validCodedValueSet.reference = "ValueSet/feces-consistentie-san"
