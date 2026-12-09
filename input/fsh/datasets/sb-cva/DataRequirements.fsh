// =====================================================================
// datasets/sb-cva/DataRequirements.fsh
// The data requirements of sb-cva only: its Group requirement and its own
// data requirements. Generic data requirements live in
// input/fsh/definitions/DataRequirements.fsh. Another dataset may use one of
// these, but the generator then warns that it must move to input/fsh/definitions/.
// Aliases: input/fsh/definitions/Aliases.fsh.
// =====================================================================

// ---------------------------------------------------------------------
// Group requirement: who is in the Group of sb-cva (`* group = "sb-cva-group"`);
// each criterion becomes a member-filter.
// ---------------------------------------------------------------------

Instance: req-sb-cva-group
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "CVA bij volwassenen (Group sb-cva)"
Description: "Patients in the sb-cva Group: adults with a stroke diagnosis since 2018."
* id = "sb-cva-group"
* version = "0.1.0"
* title = "CVA bij volwassenen (Group sb-cva)"
* description = """
Alle patiënten van 18 jaar of ouder op het moment van aanleveren met een diagnose herseninfarct (ICD-10 I63)
of hersenbloeding (ICD-10 I61, I62), inclusief subcodes, met een begindatum op of na 01-01-2018.
In HipsETL komen de patiënten daarnaast ook uit DBC's neurologie/cardiologie en uit de DASA-registratie; dat is
in dit voorbeeld weggelaten.
"""
* criteria[+].resource = #Patient
* criteria[=].param[+].name = "birthdate"
* criteria[=].param[=].value = "le{today-18y}"
* criteria[+].resource = #Condition
* criteria[=].param[+].name = "code:below"
* criteria[=].param[=].coding[+] = $ICD10NL#I61 "Intracerebrale bloeding"
* criteria[=].param[=].coding[+] = $ICD10NL#I62 "Overige niet-traumatische intracraniale bloeding"
* criteria[=].param[=].coding[+] = $ICD10NL#I63 "Cerebraal infarct"
* criteria[=].param[+].name = "onset-date"
* criteria[=].param[=].value = "ge2018-01-01"

// ---------------------------------------------------------------------
// Data requirements of sb-cva
// ---------------------------------------------------------------------

Instance: req-cva-nihss
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "NIHSS bij CVA"
Description: "NIH Stroke Scale total score, for the severity of a stroke."
* id = "cva-nihss"
* version = "0.1.0"
* title = "NIHSS bij CVA"
* description = "NIHSS-totaalscore (ernst van het CVA) vanaf 2018. Bron: HipsETL dataset_sb-cva.yaml, AlgemeneMeting (LOINC 72089-6)."
* criteria[+].resource = #Observation
* criteria[=].param[+].name = "code"
* criteria[=].param[=].value = "{od:od-nihss-total.code}"  // Reference to the observation definition.
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "value[x]"
* criteria[=].element[+] = "effective[x]"
* criteria[=].element[+] = "subject"

Instance: req-cva-acute-procedures
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "Acute CVA-verrichtingen"
Description: "Stroke procedures coded in SNOMED CT: imaging, thrombolysis, thrombectomy, bladder catheter."
* id = "cva-acute-procedures"
* version = "0.1.0"
* title = "Acute CVA-verrichtingen"
* description = "Inbrengen blaaskatheter, blaaskatheter, CTA van hoofd, CT perfusie van hersenen, CTA van aorta en carotis, MRA van hoofd, IVT, IAT. Bron: HipsETL dataset_sb-cva.yaml, Verrichting (VerrichtingTypeCodeSnomedCT). De codes staan inline; ze komen in de gegenereerde code value set van sb-cva."
* criteria[+].resource = #Procedure
* criteria[=].param[+].name = "code"
* criteria[=].param[=].value = "http://snomed.info/sct|410024004,http://snomed.info/sct|582101000119108,http://snomed.info/sct|433111008,http://snomed.info/sct|417986000,http://snomed.info/sct|417936006,http://snomed.info/sct|77381000146102,http://snomed.info/sct|397046001,http://snomed.info/sct|43748006"
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "performed[x]"
* criteria[=].element[+] = "subject"
