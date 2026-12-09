// =====================================================================
// DataRequirements.fsh
// Generic data requirements: which data, with which FHIR search filters and
// which elements, for a KPI, a questionnaire or any other use, shared by
// several datasets or not tied to one. No roles (numerator/denominator) —
// that is decided downstream.
//
// Data requirements of one dataset (its Group requirement, its own KPIs)
// live in input/fsh/datasets/<dataset>/DataRequirements.fsh. When a second
// dataset uses one of those, the generator warns that it must move here.
// Aliases: Aliases.fsh.
// =====================================================================

Instance: req-alcohol-status-recorded
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "Alcoholgebruik vastgelegd"
Description: "Alcohol use status recorded, with a coded answer."
* id = "alcohol-status-recorded"
* version = "0.1.0"
* title = "Alcoholgebruik vastgelegd"
* description = "Is de alcoholgebruikstatus vastgelegd met een gecodeerde uitslag?"
* criteria[+].resource = #Observation
* criteria[=].param[+].name = "code"
* criteria[=].param[=].coding[+] = $SCT#228273003 "Finding relating to alcohol drinking behavior (finding)"
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "value[x]"
* criteria[=].element[+] = "effective[x]"
* criteria[=].element[+] = "subject"

Instance: req-luscii-prems
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "Luscii PREMs"
Description: "Completed Luscii PREM questionnaires (remote care experience)."
* id = "luscii-prems"
* version = "0.1.0"
* title = "Luscii PREMs"
* description = "Ingevulde Luscii PREM-vragenlijsten (ervaring met zorg op afstand), vragen IC_000253 t/m IC_000257. De vragenlijst komt uit ART-DECOR; het hele formulier wordt opgevraagd."
* criteria[+].resource = #QuestionnaireResponse
* criteria[=].param[+].name = "questionnaire"
* criteria[=].param[=].value = "http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62"  // ART-DECOR; the version is pinned in terminology-lock.json
* criteria[=].param[+].name = "authored"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "questionnaire"
* criteria[=].element[+] = "authored"
* criteria[=].element[+] = "item"
* criteria[=].element[+] = "subject"
