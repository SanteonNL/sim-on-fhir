# Patient (sb-cva) - SIM on FHIR v0.1.0-snapshot-ebc5df9

## Resource Profile: Patient (sb-cva) 

**Usages:**

* Refer to this Profile: [Observation (sb-cva)](StructureDefinition-sb-cva-observation.md), [Procedure (sb-cva)](StructureDefinition-sb-cva-procedure.md) and [QuestionnaireResponse (sb-cva)](StructureDefinition-sb-cva-questionnaireresponse.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-sb-cva-patient.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-sb-cva-patient.csv), [Excel](../StructureDefinition-sb-cva-patient.xlsx), [Schematron](../StructureDefinition-sb-cva-patient.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "sb-cva-patient",
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/structuredefinition-imposeProfile",
    "valueCanonical" : "http://hl7.eu/fhir/base/StructureDefinition/patient-eu-core"
  }],
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/sb-cva-patient",
  "version" : "0.1.0-snapshot-ebc5df9",
  "name" : "SbCvaPatient",
  "title" : "Patient (sb-cva)",
  "status" : "draft",
  "date" : "2026-12-10T13:57:33+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Patient as exported in dataset sb-cva: derived from PatientSan, generated from the data requirements of the dataset. Elements the dataset does not ask for are closed.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "PatientSanFromSIMPatient",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient",
    "name" : "SIM Logical Model SIMPatient",
    "comment" : "Herkomst van de PatientSan-elementen in Patiënt (SIMPatient), met de conversietoelichting. Afgeleid van SIMPatientToFHIR; wijzigingen alleen daar aanbrengen."
  },
  {
    "identity" : "PatientSanToNlCore",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient",
    "name" : "Nictiz nl-core-Patient",
    "comment" : "Technische delta-analyse tussen PatientSan en Nictiz nl-core-Patient (referentieversie 1.0.0-alpha.2). Legt per FHIR-element binnen de IBD-scope de uitkomst van de vergelijking vast. Equivalent betekent dat het element is beoordeeld en er geen relevant technisch verschil is vastgesteld. 🟡 Verschil vastgesteld of nader te beoordelen."
  },
  {
    "identity" : "requirements-Patient",
    "uri" : "http://ig.nictiz.nl/gbb/Requirements/Patient",
    "name" : "Information requirements for Patient"
  },
  {
    "identity" : "lm-Patient",
    "uri" : "http://ig.nictiz.nl/gbb/StructureDefinition/LogicalModelPatient",
    "name" : "Logical model for Patient"
  },
  {
    "identity" : "rim",
    "uri" : "http://hl7.org/v3",
    "name" : "RIM Mapping"
  },
  {
    "identity" : "cda",
    "uri" : "http://hl7.org/v3/cda",
    "name" : "CDA (R2)"
  },
  {
    "identity" : "w5",
    "uri" : "http://hl7.org/fhir/fivews",
    "name" : "FiveWs Pattern Mapping"
  },
  {
    "identity" : "v2",
    "uri" : "http://hl7.org/v2",
    "name" : "HL7 v2 Mapping"
  },
  {
    "identity" : "loinc",
    "uri" : "http://loinc.org",
    "name" : "LOINC code for the element"
  }],
  "kind" : "resource",
  "abstract" : false,
  "type" : "Patient",
  "baseDefinition" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/patient-san",
  "derivation" : "constraint",
  "differential" : {
    "element" : [{
      "id" : "Patient",
      "path" : "Patient"
    },
    {
      "id" : "Patient.active",
      "path" : "Patient.active",
      "max" : "0"
    },
    {
      "id" : "Patient.name",
      "path" : "Patient.name",
      "max" : "0"
    },
    {
      "id" : "Patient.telecom",
      "path" : "Patient.telecom",
      "max" : "0"
    },
    {
      "id" : "Patient.deceased[x]",
      "path" : "Patient.deceased[x]",
      "max" : "0"
    },
    {
      "id" : "Patient.deceased[x]:deceasedBoolean",
      "path" : "Patient.deceased[x]",
      "sliceName" : "deceasedBoolean",
      "max" : "0",
      "type" : [{
        "code" : "boolean"
      }]
    },
    {
      "id" : "Patient.deceased[x]:deceasedDateTime",
      "path" : "Patient.deceased[x]",
      "sliceName" : "deceasedDateTime",
      "max" : "0",
      "type" : [{
        "code" : "dateTime"
      }]
    },
    {
      "id" : "Patient.address",
      "path" : "Patient.address",
      "max" : "0"
    },
    {
      "id" : "Patient.maritalStatus",
      "path" : "Patient.maritalStatus",
      "max" : "0"
    },
    {
      "id" : "Patient.multipleBirth[x]",
      "path" : "Patient.multipleBirth[x]",
      "max" : "0"
    },
    {
      "id" : "Patient.multipleBirth[x]:multipleBirthBoolean",
      "path" : "Patient.multipleBirth[x]",
      "sliceName" : "multipleBirthBoolean",
      "max" : "0",
      "type" : [{
        "code" : "boolean"
      }]
    },
    {
      "id" : "Patient.multipleBirth[x]:multipleBirthInteger",
      "path" : "Patient.multipleBirth[x]",
      "sliceName" : "multipleBirthInteger",
      "max" : "0",
      "type" : [{
        "code" : "integer"
      }]
    },
    {
      "id" : "Patient.photo",
      "path" : "Patient.photo",
      "max" : "0"
    },
    {
      "id" : "Patient.contact",
      "path" : "Patient.contact",
      "max" : "0"
    },
    {
      "id" : "Patient.communication",
      "path" : "Patient.communication",
      "max" : "0"
    },
    {
      "id" : "Patient.generalPractitioner",
      "path" : "Patient.generalPractitioner",
      "max" : "0"
    },
    {
      "id" : "Patient.managingOrganization",
      "path" : "Patient.managingOrganization",
      "max" : "0"
    },
    {
      "id" : "Patient.link",
      "path" : "Patient.link",
      "max" : "0"
    }]
  }
}

```
