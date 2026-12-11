// =====================================================================
// datasets/sb-ibd/DataRequirements.fsh
// The data requirements of sb-ibd only: its Group requirement and its KPIs.
// Generic data requirements live in input/fsh/definitions/DataRequirements.fsh.
// Another dataset may use one of these, but the generator then warns that it
// must move to input/fsh/definitions/.
// Aliases: input/fsh/definitions/Aliases.fsh.
// =====================================================================

// ---------------------------------------------------------------------
// Group requirement: who is in the Group of sb-ibd (`* group = "sb-ibd-group"`);
// each criterion becomes a member-filter.
// ---------------------------------------------------------------------

Instance: req-sb-ibd-group
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "IBD bij volwassenen (Group sb-ibd)"
Description: "Patients in the sb-ibd Group: adults with an IBD DBC since 2018."
* id = "sb-ibd-group"
* version = "0.1.0"
* title = "IBD bij volwassenen (Group sb-ibd)"
* description = """
**IBD bij volwassenen** (HIX: cohort_sb-ibd_dbc.sql). Alle patiënten van 18 jaar of ouder op het moment van
aanleveren met een geldige DOT (niet vervallen) met zorgtype 11 of 21, geopend op of na 01-01-2018, en:

- 0313 Interne Geneeskunde met diagnose 922 of 923 (internist met specialisatie maag-darm-leverziekten); of
- 0318 Maag-Darm-Leverziekten met diagnose 601 of 602.

De startdatum 01-01-2018 is bewust niet dynamisch.

**Nog niet in deze definitie** (staat wel in de Group-beschrijving van de query):

- *IBD bij kinderen*: een Paris-classificatie (Crohn of CU) op of na 01-01-2020 én een DOT 0316
  Kindergeneeskunde met diagnose 3303, 3308, 3311, 3314, 3315 of 3399, zonder leeftijdsgrens. Dit is een
  tweede, alternatieve tak (OF); een Group met member-filters kent alleen EN.
- *ZBJ_IBD*: patiënten met een CarePlan-categorie ZBJ_IBD gestart op of na 01-01-2018 (alleen in de
  toelichting van de query, niet in de SQL zelf).
"""
* criteria[+].resource = #Patient
* criteria[=].param[+].name = "birthdate"
* criteria[=].param[=].value = "le{today-18y}"
* criteria[+].resource = #EpisodeOfCare
* criteria[=].param[+].name = "type"
* criteria[=].param[=].coding[+] = $NZaZorgtype#11 "Reguliere zorg"
* criteria[=].param[=].coding[+] = $NZaZorgtype#21 "Vervolg"
* criteria[=].param[+].name = "status"
* criteria[=].param[=].value = "active,finished"
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "lt2018-01-01"
// DBC-diagnosecodes (DBC Onderhoud): één codesysteem per specialisme,
// urn:oid:2.16.840.1.113883.2.4.3.27.15.4.<specialisme zonder voorloopnullen>.
// 0313 Interne Geneeskunde 922, 923 (internist MDL) en 0318 Maag-Darm-Leverziekten 601, 602.
// R4-zoekparameter condition (EpisodeOfCare.diagnosis.condition), geketend naar Condition.code.
// Displays: the NZa Elektronische Typeringslijst (validated by the generator against nza-dbc-diagnose).
* criteria[=].param[+].name = "condition:Condition.code"
* criteria[=].param[=].coding[+] = $DBCDiagnose0313#922 "Crohn"
* criteria[=].param[=].coding[+] = $DBCDiagnose0313#923 "Colitis ulcerosa"
* criteria[=].param[=].coding[+] = $DBCDiagnose0318#601 "Morbus Crohn"
* criteria[=].param[=].coding[+] = $DBCDiagnose0318#602 "Colitis ulcerosa"
* criteria[+].resource = #CarePlan
* criteria[=].param[+].name = "category"
* criteria[=].param[=].coding[+] = https://santeon.nl/sct#IC_000275 "Thuismonitoring IBD ZBJ"
* postFilter[+].description = "De DOT moet op of na 01-01-2018 geopend zijn. Een FHIR-datumzoekactie op EpisodeOfCare.period (`date=ge2018-01-01`) selecteert elke DOT die 2018 of later overlapt, dus ook een DOT die eerder begon; de begindatum wordt daarom na de query gecontroleerd."
* postFilter[=].expression = "EpisodeOfCare.period.start >= @2018-01-01"

// ---------------------------------------------------------------------
// KPIs of sb-ibd
// ---------------------------------------------------------------------

Instance: req-k312-scopie
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "K3.1.2 Scopie"
Description: "Number of adult IBD patients with a scopie since 2018."
* id = "k312-scopie"
* version = "0.1.0"
* title = "K3.1.2 Scopie"
* description = "Aantal volwassen IBD-patiënten met een scopie-verrichting vanaf 2018. Alleen de NZa-scopiecodes 034620, 034686, 034690 en 035582; de codes staan inline."
* criteria[+].resource = #Procedure
* criteria[=].param[+].name = "code"
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#034620 "Diagnostische endoscopie van oesofagus, maag en/of duodenum met behulp van flexibele endoscoop, eventueel inclusief biopten of antroduodenale manometrie."
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#034686 "Diagnostische endoscopie van het colon met behulp van flexibele endoscoop, eventueel inclusief biopten, poliepectomie of colonmanometrie."
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#034690 "Diagnostische endoscopie alleen van het sigmoïd met behulp van een flexibele endoscoop, inclusief eventuele biopten en poliepectomie."
* criteria[=].param[=].coding[+] = $NZaZorgactiviteit#035582 "Diagnostische laparoscopie, inclusief eventuele proefexcisie(s) (excl. bij vruchtbaarheidsproblematiek, zie 035583)."
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "performed[x]"
* criteria[=].element[+] = "subject"

// One requirement per kind of data, not per indicator: the calprotectin
// measurements below serve K3.6.1, K3.6.1.1, K3.6.1.2, K3.6.2 and K3.6.6(.1/.2);
// the counting (per person-year, >= 1, >= 4) happens downstream
// (HipsETL indicatoren/zorgtrajecten/30_gold_ibd.r). An indicator that needs
// this data plus more builds on it with requirement[+].
Instance: req-ibd-calprotectine
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "K3.6.6 Calprotectinemetingen"
Description: "Faecal calprotectin measurements of adult IBD patients since 2018, lab and home tests."
* id = "ibd-calprotectine"
* version = "0.1.0"
* title = "K3.6.6 Calprotectinemetingen"
* description = """
Fecaal calprotectinemetingen (LOINC 38445-3) vanaf 2018, uit het lab en thuis. Nodig voor:

- K3.6.6 Percentage patiënten met een calprotectinemeting, met K3.6.6.1 (labmeting) en K3.6.6.2 (thuismeting);
- K3.6.1 Aantal calprotectinemetingen per persoonsjaar, met K3.6.1.1 (lab) en K3.6.1.2 (thuis);
- K3.6.2 Percentage patiënten met 4 of meer calprotectinemetingen.

Een thuismeting heeft als meetmethode SNOMED CT 409978001 *zelfonderzoek*; een labmeting heeft geen
meetmethode. Daarom wordt `method` meegeleverd. Wie geteld wordt (ten minste 1, ten minste 4, per
persoonsjaar) bepaalt de berekening, niet deze requirement.
"""
* criteria[+].resource = #Observation
* criteria[=].param[+].name = "code"
* criteria[=].param[=].coding[+] = $LOINC#38445-3 "Calprotectin [Mass/mass] in Stool"
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "value[x]"
* criteria[=].element[+] = "effective[x]"
* criteria[=].element[+] = "method"
* criteria[=].element[+] = "subject"
* postFilter[+].description = "Per patiënt telt één meting per kalenderdag: de laatste van die dag. Meerdere uitslagen op één dag zijn meestal dubbel ingevoerd. Dit gebeurt in de berekening, niet in de export."
* postFilter[=].expression = "Observation per subject and effective.toDate(): keep the one with the latest effective"

Instance: req-k363-calprotectin-before-scopie
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "K3.6.3 Calprotectine voor scopie"
Description: "Share of scopies preceded by a faecal calprotectin measurement."
* id = "k363-calprotectin-before-scopie"
* version = "0.1.0"
* title = "K3.6.3 Calprotectine voor scopie"
* description = "Percentage scopieën waarbij in de 90 dagen voorafgaand aan de scopie ten minste één fecaal calprotectinemeting is uitgevoerd. De scopieën komen uit K3.1.2 en de metingen uit K3.6.6; deze requirement voegt alleen de datumrelatie toe."
// The scopies and the calprotectin measurements: everything both ask for is part of this requirement.
* requirement[+] = "k312-scopie"
* requirement[+] = "ibd-calprotectine"
* postFilter[+].description = "A calprotectin measurement counts only when it falls within the 90 days up to and including the start of a scopie of the same patient. A date relation between two resources cannot be expressed in a FHIR search."
* postFilter[=].expression = "Observation.effective >= Procedure.performed.start - 90 days and Observation.effective <= Procedure.performed.start and Observation.subject = Procedure.subject"

Instance: req-ibd-feces-consistency
InstanceOf: DataRequirementDefinition
Usage: #definition
Title: "Consistentie van feces bij IBD"
Description: "Recorded stool consistency (illustrative example of a local answer value set)."
* id = "ibd-feces-consistency"
* version = "0.1.0"
* title = "Consistentie van feces bij IBD"
* description = "Vastgelegde consistentie van de ontlasting vanaf 2018, met een gecodeerd antwoord uit de lokale ValueSet FecesConsistentieSan. Voorbeeld."
* criteria[+].resource = #Observation
* criteria[=].param[+].name = "code"
* criteria[=].param[=].coding[+] = $SCT#249618009 "consistentie van feces"
* criteria[=].param[+].name = "date"
* criteria[=].param[=].value = "ge2018-01-01"
* criteria[=].element[+] = "code"
* criteria[=].element[+] = "value[x]"
* criteria[=].element[+] = "effective[x]"
* criteria[=].element[+] = "subject"
