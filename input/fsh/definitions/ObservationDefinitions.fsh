// =====================================================================
// ObservationDefinitions.fsh
// Generic measurements: one ObservationDefinition per measurement, shared by
// several datasets or not (yet) used by any. These are the single source for
// code, value type, unit and permitted answers; the generated observation
// profile derives one invariant from each of them. The codes of all
// ObservationDefinitions, generic and per dataset, together form the generated
// ValueSet ObservationCodesSan (input/fsh/ValueSets/ObservationCodesSan.fsh),
// bound to ObservationSan.code.
//
// Measurements that only one dataset uses live in
// input/fsh/datasets/<dataset>/ObservationDefinitions.fsh. When a second
// dataset uses one of those, the generator warns that it must move here.
// Aliases: Aliases.fsh.
// =====================================================================


// --- coded result ----------------------------------------------------
Instance: od-alcohol-use
InstanceOf: ObservationDefinition
Usage: #definition
Title: "Alcoholgebruik"
Description: "Alcohol use status; the answer is a code from the valid coded value set."
* category = $ObsCategory#social-history
* code = $SCT#228273003 "Finding relating to alcohol drinking behavior (finding)"
* preferredReportName = "Alcoholgebruik"
* permittedDataType = #CodeableConcept
// The answers are the zib value set AlcoholGebruikStatusCodelijst, maintained in ART-DECOR.
// It is referenced by its canonical URL (without version); the generator finds it on ART-DECOR and
// pins the version that the generated profile uses in terminology-lock.json.
* validCodedValueSet.reference = "http://decor.nictiz.nl/fhir/ValueSet/2.16.840.1.113883.2.4.3.11.60.40.2.7.3.2"

Instance: od-smoking-status
InstanceOf: ObservationDefinition
Usage: #definition
Title: "Rookstatus"
Description: "Tobacco smoking status (illustrative); the answers come from the Nationale Terminologieserver. No KPI uses this measurement yet, so it is not part of the generated model."
* category = $ObsCategory#social-history
* code = $LOINC#72166-2 "Tobacco smoking status"
* preferredReportName = "Rookstatus"
* permittedDataType = #CodeableConcept
// The answers are a SNOMED ECL query on the NTS (smoker, non-smoker, ex-smoker and their
// descendants). Such a set cannot be downloaded: it is pinned in terminology-lock.json as reference
// only, and membership is asked from the NTS ($validate-code).
* validCodedValueSet.reference = "http://snomed.info/sct?fhir_vs=ecl/%3C%3C%2077176002%20OR%20%3C%3C%208392000%20OR%20%3C%3C%208517006"