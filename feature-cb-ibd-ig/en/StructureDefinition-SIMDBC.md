# DBC/Zorgtraject (model) - SIM on FHIR v0.1.0-snapshot-f2f42d0

## Logical Model: DBC/Zorgtraject (model) 

**Usages:**

* Refer to this Logical Model: [Contact (model)](StructureDefinition-SIMContact.md) and [Verrichting (model)](StructureDefinition-SIMVerrichting.md)

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-SIMDBC.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-SIMDBC.csv), [Excel](../StructureDefinition-SIMDBC.xlsx) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "SIMDBC",
  "extension" : [{
    "url" : "http://hl7.org/fhir/StructureDefinition/structuredefinition-type-characteristics",
    "valueCode" : "can-be-target"
  }],
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMDBC",
  "version" : "0.1.0-snapshot-f2f42d0",
  "name" : "SIMDBC",
  "title" : "DBC/Zorgtraject (model)",
  "status" : "draft",
  "date" : "2026-12-10T13:57:37+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Generiek logisch model voor een DBC binnen het Santeon Informatiemodel.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "SIMDBCFromSIMCSV",
    "uri" : "urn:santeon:sim:csv",
    "name" : "SIM CSV",
    "comment" : "Herleidbaarheid van SIMDBC-elementen naar de oorspronkelijke SIM CSV-attributen."
  },
  {
    "identity" : "SIMDBCToFHIR",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/episodeOfCare-san",
    "name" : "FHIR-mapping naar EpisodeOfCareSan",
    "comment" : "Mapping van SIMDBC-elementen naar het Santeon FHIR-profiel EpisodeOfCareSan, inclusief harmonisatie met FHIR-standaarden en toelichting op benodigde conversies van gegevens uit SIM-CSV."
  }],
  "kind" : "logical",
  "abstract" : false,
  "type" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMDBC",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/Base",
  "derivation" : "specialization",
  "differential" : {
    "element" : [{
      "id" : "SIMDBC",
      "path" : "SIMDBC",
      "short" : "DBC/Zorgtraject (model)",
      "definition" : "Generiek logisch model voor een DBC binnen het Santeon Informatiemodel."
    },
    {
      "id" : "SIMDBC.Patient",
      "path" : "SIMDBC.Patient",
      "short" : "Patiënt op wie de DBC betrekking heeft",
      "definition" : "Patiënt op wie de DBC betrekking heeft",
      "min" : 1,
      "max" : "1",
      "type" : [{
        "code" : "Reference",
        "targetProfile" : ["https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMPatient"]
      }],
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;Identificatienummer"
      },
      {
        "identity" : "SIMDBCToFHIR",
        "map" : "EpisodeOfCare.patient",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV-kolom Identificatienummer wordt gebruikt voor de verwijzing naar de patiënt op wie de DBC betrekking heeft."
      }]
    },
    {
      "id" : "SIMDBC.SubtrajectNummer",
      "path" : "SIMDBC.SubtrajectNummer",
      "short" : "Identificatienummer van het DBC-subtraject, uniek binnen de patiënt",
      "definition" : "Identificatienummer van het DBC-subtraject, uniek binnen de patiënt",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Identifier"
      }],
      "mapping" : [{
        "identity" : "SIMDBCToFHIR",
        "map" : "EpisodeOfCare.identifier",
        "comment" : "Als één EpisodeOfCare één DBC-subtraject representeert, is de SIM-CSV-kolom SubtrajectNr de bron voor Identifier.value. De hashing en de samenstelling van de sleutel worden gevalideerd tegen de ETL-specificatie."
      }]
    },
    {
      "id" : "SIMDBC.SubtrajectNummer.value",
      "path" : "SIMDBC.SubtrajectNummer.value",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;SubtrajectNr"
      }]
    },
    {
      "id" : "SIMDBC.Diagnose",
      "path" : "SIMDBC.Diagnose",
      "short" : "Diagnose behorend bij de DBC",
      "definition" : "Diagnose behorend bij de DBC",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }]
    },
    {
      "id" : "SIMDBC.Diagnose.coding.code",
      "path" : "SIMDBC.Diagnose.coding.code",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;DiagnoseCode"
      }]
    },
    {
      "id" : "SIMDBC.Diagnose.coding.display",
      "path" : "SIMDBC.Diagnose.coding.display",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;DiagnoseOmschrijving"
      }]
    },
    {
      "id" : "SIMDBC.SpecialismeDiagnose",
      "path" : "SIMDBC.SpecialismeDiagnose",
      "short" : "Specialisme en diagnose behorend bij de DBC",
      "definition" : "Specialisme en diagnose behorend bij de DBC",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }]
    },
    {
      "id" : "SIMDBC.SpecialismeDiagnose.coding.system",
      "path" : "SIMDBC.SpecialismeDiagnose.coding.system",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;SpecialismeDiagnoseSysteem"
      }]
    },
    {
      "id" : "SIMDBC.SpecialismeDiagnose.coding.code",
      "path" : "SIMDBC.SpecialismeDiagnose.coding.code",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;SpecialismeDiagnoseCode"
      }]
    },
    {
      "id" : "SIMDBC.SpecialismeDiagnose.coding.display",
      "path" : "SIMDBC.SpecialismeDiagnose.coding.display",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;SpecialismeDiagnoseOmschrijving"
      }]
    },
    {
      "id" : "SIMDBC.ZorgType",
      "path" : "SIMDBC.ZorgType",
      "short" : "Zorgtype van de DBC",
      "definition" : "Zorgtype van de DBC",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }],
      "mapping" : [{
        "identity" : "SIMDBCToFHIR",
        "map" : "EpisodeOfCare.type",
        "comment" : "Structuurconversie: de codevelden voor het zorgtype uit de SIM-CSV vormen samen een Coding binnen EpisodeOfCare.type, mits het DBC-zorgtype de zorgepisode inhoudelijk classificeert."
      }]
    },
    {
      "id" : "SIMDBC.ZorgType.coding.system",
      "path" : "SIMDBC.ZorgType.coding.system",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;ZorgTypeCodeSysteem"
      }]
    },
    {
      "id" : "SIMDBC.ZorgType.coding.code",
      "path" : "SIMDBC.ZorgType.coding.code",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;ZorgTypeCode"
      }]
    },
    {
      "id" : "SIMDBC.ZorgType.coding.display",
      "path" : "SIMDBC.ZorgType.coding.display",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;ZorgTypeOmschrijving"
      }]
    },
    {
      "id" : "SIMDBC.ZorgProduct",
      "path" : "SIMDBC.ZorgProduct",
      "short" : "Zorgproduct van de DBC",
      "definition" : "Zorgproduct van de DBC",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "CodeableConcept"
      }]
    },
    {
      "id" : "SIMDBC.ZorgProduct.coding.system",
      "path" : "SIMDBC.ZorgProduct.coding.system",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;ZorgProductCodeSysteem"
      }]
    },
    {
      "id" : "SIMDBC.ZorgProduct.coding.code",
      "path" : "SIMDBC.ZorgProduct.coding.code",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;ZorgProductCode"
      }]
    },
    {
      "id" : "SIMDBC.ZorgProduct.coding.display",
      "path" : "SIMDBC.ZorgProduct.coding.display",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;ZorgProductOmschrijving"
      }]
    },
    {
      "id" : "SIMDBC.Gevuld",
      "path" : "SIMDBC.Gevuld",
      "short" : "Geeft aan of de DBC verrichtingen bevat",
      "definition" : "Geeft aan of de DBC verrichtingen bevat",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "boolean"
      }],
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;DBCgevuld"
      }]
    },
    {
      "id" : "SIMDBC.Geldig",
      "path" : "SIMDBC.Geldig",
      "short" : "Geeft aan of het DBC-subtraject administratief geldig is.",
      "definition" : "Geeft aan of het DBC-subtraject administratief geldig is.",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "boolean"
      }],
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;DBCgeldig",
        "comment" : "(niet vervallen; HIX: VERVALLEN = 0)"
      },
      {
        "identity" : "SIMDBCToFHIR",
        "map" : "EpisodeOfCare.status",
        "comment" : "Afleiding nog te valideren: Geldig beschrijft de administratieve geldigheid van het DBC-subtraject. Vaststellen of Geldig en SluitingsDatum samen voldoende informatie geven om de status van de zorgepisode te bepalen."
      }]
    },
    {
      "id" : "SIMDBC.OpeningsDatum",
      "path" : "SIMDBC.OpeningsDatum",
      "short" : "Openingsdatum van de DBC",
      "definition" : "Openingsdatum van de DBC",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "date"
      }],
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;DBCOpeningsDatum"
      },
      {
        "identity" : "SIMDBCToFHIR",
        "map" : "EpisodeOfCare.period.start",
        "comment" : "Structuurconversie: als de DBC-openingsdatum het begin van de zorgepisode aangeeft, wordt OpeningsDatum (date) vastgelegd in period.start (dateTime) met behoud van datumprecisie."
      }]
    },
    {
      "id" : "SIMDBC.SluitingsDatum",
      "path" : "SIMDBC.SluitingsDatum",
      "short" : "Sluitingsdatum van de DBC",
      "definition" : "Sluitingsdatum van de DBC",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "date"
      }],
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;DBCSluitingsDatum"
      },
      {
        "identity" : "SIMDBCToFHIR",
        "map" : "EpisodeOfCare.period.end",
        "comment" : "Structuurconversie: als de DBC-sluitingsdatum het einde van de zorgepisode aangeeft, wordt SluitingsDatum (date) vastgelegd in period.end (dateTime) met behoud van datumprecisie."
      }]
    },
    {
      "id" : "SIMDBC.UitvoerderSpecialisme",
      "path" : "SIMDBC.UitvoerderSpecialisme",
      "short" : "Specialisme van de uitvoerder",
      "definition" : "Specialisme van de uitvoerder",
      "min" : 0,
      "max" : "1",
      "type" : [{
        "code" : "Coding"
      }]
    },
    {
      "id" : "SIMDBC.UitvoerderSpecialisme.system",
      "path" : "SIMDBC.UitvoerderSpecialisme.system",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;Uitvoerder_SpecialismeSysteem"
      }]
    },
    {
      "id" : "SIMDBC.UitvoerderSpecialisme.code",
      "path" : "SIMDBC.UitvoerderSpecialisme.code",
      "mapping" : [{
        "identity" : "SIMDBCFromSIMCSV",
        "map" : "DBC;Uitvoerder_Specialisme"
      }]
    }]
  }
}

```
