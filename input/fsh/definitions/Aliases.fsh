// =====================================================================
// Aliases.fsh
// Code systems used by the definitions, generic and dataset-specific alike.
// FSH aliases apply to the whole project, so they are defined once, here.
// =====================================================================

// --- terminologies ---------------------------------------------------
Alias: $LOINC = http://loinc.org
Alias: $SCT = http://snomed.info/sct
Alias: $UCUM = http://unitsofmeasure.org
Alias: $ObsCategory = http://terminology.hl7.org/CodeSystem/observation-category
Alias: $ICD10NL = http://hl7.org/fhir/sid/icd-10-nl

// --- NZa / DBC Onderhoud ---------------------------------------------
Alias: $NZaZorgactiviteit = urn:oid:2.16.840.1.113883.2.4.3.27.15.5
Alias: $NZaZorgtype = https://declaratie.nza.nl/zorgtype
// DBC diagnosis codes: one code system per specialism,
// urn:oid:2.16.840.1.113883.2.4.3.27.15.4.<specialism without leading zeros>.
Alias: $DBCDiagnose0313 = urn:oid:2.16.840.1.113883.2.4.3.27.15.4.313
Alias: $DBCDiagnose0318 = urn:oid:2.16.840.1.113883.2.4.3.27.15.4.318
