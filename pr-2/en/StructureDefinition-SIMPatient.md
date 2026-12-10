# Patiënt (model) - SIM on FHIR v0.1.0-snapshot-ebc5df9

## Logical Model: Patiënt (model) 

**Usages:**

* Refer to this Logical Model: [Algemene meting (model)](StructureDefinition-SIMAlgemeneMeting.md), [Zorgplan (model)](StructureDefinition-SIMCarePlan.md), [Contact (model)](StructureDefinition-SIMContact.md), [DBC/Zorgtraject (model)](StructureDefinition-SIMDBC.md)... Show 4 more, [Fasering (model)](StructureDefinition-SIMFasering.md), [Medicatieafspraak (model)](StructureDefinition-SIMMedicatieAfspraak.md), [Verrichting (model)](StructureDefinition-SIMVerrichting.md) and [Vragenlijstantwoord (model)](StructureDefinition-SIMVragenlijstAntwoord.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-SIMPatient.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-SIMPatient.csv), [Excel](../StructureDefinition-SIMPatient.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "SIMPatient",
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/structuredefinition-type-characteristics",
    "valueCode" : "can-be-target"
  }],
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient",
  "version" : "0.1.0-snapshot-ebc5df9",
  "name" : "SIMPatient",
  "title" : "Patiënt (model)",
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
  "description" : "Generiek logisch model voor patiëntgegevens binnen het Santeon Informatiemodel.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "SIMPatientFromSIMCSV",
    "uri" : "urn:santeon:sim:csv",
    "name" : "SIM CSV",
    "comment" : "Herleidbaarheid van SIMPatient-elementen naar de oorspronkelijke SIM CSV-attributen."
  },
  {
    "identity" : "SIMPatientToGBB",
    "uri" : "http://ig.nictiz.nl/gbb/StructureDefinition/LogicalModelPatient",
    "name" : "Nictiz GBB-afsprakenmodel",
    "comment" : "Semantische vergelijking tussen SIMPatient en Nictiz GBB Patient (referentieversie 1.0.0-alpha.2). Legt per element binnen de IBD-scope de uitkomst van de vergelijking vast. Equivalent betekent dat het element is beoordeeld en er geen relevant semantisch verschil is vastgesteld. 🟡 Verschil vastgesteld of nader te beoordelen."
  },
  {
    "identity" : "SIMPatientToFHIR",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/patient-san",
    "name" : "FHIR-mapping naar PatientSan",
    "comment" : "Mapping van SIMPatient-elementen naar het Santeon FHIR-profiel PatientSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
  }],
  "kind" : "logical",
  "abstract" : false,
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "SIMPatient",
      "path" : "SIMPatient",
      "short" : "Patiënt (model)",
      "definition" : "Generiek logisch model voor patiëntgegevens binnen het Santeon Informatiemodel."
    },
    {
      "id" : "SIMPatient.Identificatienummer",
      "path" : "SIMPatient.Identificatienummer",
      "short" : "Identificatienummer van de patiënt",
      "definition" : "Identificatienummer van de patiënt",
      "min" : 1,
      "max" : "*",
      "type" : [{
        "code" : "Identifier"
      }],
      "mapping" : [{
        "identity" : "SIMPatientToGBB",
        "map" : "Patient.patientIdentificationNumber",
        "comment" : "Equivalent"
      },
      {
        "identity" : "SIMPatientToFHIR",
        "map" : "Patient.identifier",
        "comment" : "Afleiding: de waarde uit de SIM-CSV-kolom Identificatienummer wordt na hashing vastgelegd in Identifier.value."
      }]
    },
    {
      "id" : "SIMPatient.Identificatienummer.value",
      "path" : "SIMPatient.Identificatienummer.value",
      "mapping" : [{
        "identity" : "SIMPatientFromSIMCSV",
        "map" : "Patient;Identificatienummer"
      }]
    },
    {
      "id" : "SIMPatient.Geslacht",
      "path" : "SIMPatient.Geslacht",
      "short" : "Geslacht van de patiënt",
      "definition" : "Geslacht van de patiënt",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMPatientToGBB",
        "map" : "Patient.gender",
        "comment" : "Equivalent"
      },
      {
        "identity" : "SIMPatientToFHIR",
        "map" : "Patient.gender",
        "comment" : "Terminologieconversie: SIM-CSV gebruikt nog GeslachtCodelijst ZIB 2020, FHIR gebruikt AdministrativeGender. Er bestaat een Nictiz-ConceptMap GeslachtCodelijst-to-AdministrativeGender (http://nictiz.nl/fhir/ConceptMap/GeslachtCodelijst-to-AdministrativeGender, zib2020, draft) indien nodig: M naar male, F naar female, UN naar other (narrower), UNK naar unknown; toepassing van deze ConceptMap in de ETL nog te bevestigen."
      }]
    },
    {
      "id" : "SIMPatient.Geslacht.coding.system",
      "path" : "SIMPatient.Geslacht.coding.system",
      "mapping" : [{
        "identity" : "SIMPatientFromSIMCSV",
        "map" : "Patient;GeslachtCodeSysteem"
      }]
    },
    {
      "id" : "SIMPatient.Geslacht.coding.code",
      "path" : "SIMPatient.Geslacht.coding.code",
      "mapping" : [{
        "identity" : "SIMPatientFromSIMCSV",
        "map" : "Patient;GeslachtCode",
        "comment" : "SIM gebruikt nog GeslachtCodelijst ZIB 2020."
      }]
    },
    {
      "id" : "SIMPatient.Geslacht.coding.display",
      "path" : "SIMPatient.Geslacht.coding.display",
      "mapping" : [{
        "identity" : "SIMPatientFromSIMCSV",
        "map" : "Patient;GeslachtOmschrijving"
      }]
    },
    {
      "id" : "SIMPatient.Geboortedatum",
      "path" : "SIMPatient.Geboortedatum",
      "short" : "Geboortedatum van de patiënt",
      "definition" : "Geboortedatum van de patiënt",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "date"
      }],
      "mapping" : [{
        "identity" : "SIMPatientFromSIMCSV",
        "map" : "Patient;Geboortedatum"
      },
      {
        "identity" : "SIMPatientToGBB",
        "map" : "Patient.dateOfBirth",
        "comment" : "Equivalent"
      },
      {
        "identity" : "SIMPatientToFHIR",
        "map" : "Patient.birthDate",
        "comment" : "Direct: SIM-CSV date wordt overgenomen als FHIR date."
      }]
    },
    {
      "id" : "SIMPatient.DatumOverlijden",
      "path" : "SIMPatient.DatumOverlijden",
      "short" : "Datum waarop de patiënt is overleden",
      "definition" : "Datum waarop de patiënt is overleden",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "dateTime"
      }],
      "mapping" : [{
        "identity" : "SIMPatientFromSIMCSV",
        "map" : "Patient;DatumOverlijden"
      },
      {
        "identity" : "SIMPatientToGBB",
        "map" : "Patient.deceased[x]",
        "comment" : "🟡 SIMPatient legt de overlijdensdatum vast, eventueel met tijdstip. De GBB ondersteunt daarnaast een booleaanse overlijdensstatus."
      },
      {
        "identity" : "SIMPatientToFHIR",
        "map" : "Patient.deceasedDateTime",
        "comment" : "Datatypeconversie: SIM-CSV levert een date, FHIR gebruikt dateTime de dagprecisie blijft behouden; SIM-CSV bevat geen deceasedBoolean FHIR-profiel wel"
      }]
    }]
  }
}

```
