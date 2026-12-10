# EpisodeOfCare (SAN) - SIM on FHIR v0.1.0-snapshot-f2f42d0

## Resource Profile: EpisodeOfCare (SAN) 

**Usages:**

* This Profile is not used by any profiles in this Specification

You can also check for [usages in the FHIR IG Statistics](https://packages2.fhir.org/xig/resource/santeon.sim-on-fhir|current/StructureDefinition/StructureDefinition-episodeOfCare-san.json)

### Formal Views of Profile Content

 [Description Differentials, Snapshots, and other representations](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#structure-definitions). 

 

Other representations of profile: [CSV](../StructureDefinition-episodeOfCare-san.csv), [Excel](../StructureDefinition-episodeOfCare-san.xlsx), [Schematron](../StructureDefinition-episodeOfCare-san.sch) 



## Resource Content

```json
{
  "resourceType" : "StructureDefinition",
  "id" : "episodeOfCare-san",
  "url" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/episodeOfCare-san",
  "version" : "0.1.0-snapshot-f2f42d0",
  "name" : "EpisodeOfCareSan",
  "title" : "EpisodeOfCare (SAN)",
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
  "description" : "Santeon FHIR R4-profiel voor zorgepisodes, gebaseerd op het Santeon Informatiemodel (SIMDBC) en afgeleid van FHIR R4 EpisodeOfCare.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "fhirVersion" : "4.0.1",
  "mapping" : [{
    "identity" : "EpisodeOfCareSanFromSIMDBC",
    "uri" : "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/SIMDBC",
    "name" : "SIM Logical Model SIMDBC",
    "comment" : "Herkomst van de EpisodeOfCareSan-elementen in DBC/Zorgtraject (SIMDBC), met de conversietoelichting. Afgeleid van SIMDBCToFHIR; wijzigingen alleen daar aanbrengen."
  },
  {
    "identity" : "workflow",
    "uri" : "http://hl7.org/fhir/workflow",
    "name" : "Workflow Pattern"
  },
  {
    "identity" : "rim",
    "uri" : "http://hl7.org/v3",
    "name" : "RIM Mapping"
  },
  {
    "identity" : "w5",
    "uri" : "http://hl7.org/fhir/fivews",
    "name" : "FiveWs Pattern Mapping"
  }],
  "kind" : "resource",
  "abstract" : false,
  "type" : "EpisodeOfCare",
  "baseDefinition" : "http://hl7.org/fhir/StructureDefinition/EpisodeOfCare",
  "derivation" : "constraint",
  "differential" : {
    "element" : [{
      "id" : "EpisodeOfCare",
      "path" : "EpisodeOfCare"
    },
    {
      "id" : "EpisodeOfCare.identifier",
      "path" : "EpisodeOfCare.identifier",
      "mapping" : [{
        "identity" : "EpisodeOfCareSanFromSIMDBC",
        "map" : "SIMDBC.SubtrajectNummer",
        "comment" : "Als één EpisodeOfCare één DBC-subtraject representeert, is de SIM-CSV-kolom SubtrajectNr de bron voor Identifier.value. De hashing en de samenstelling van de sleutel worden gevalideerd tegen de ETL-specificatie."
      }]
    },
    {
      "id" : "EpisodeOfCare.status",
      "path" : "EpisodeOfCare.status",
      "mapping" : [{
        "identity" : "EpisodeOfCareSanFromSIMDBC",
        "map" : "SIMDBC.Geldig",
        "comment" : "Afleiding nog te valideren: Geldig beschrijft de administratieve geldigheid van het DBC-subtraject. Vaststellen of Geldig en SluitingsDatum samen voldoende informatie geven om de status van de zorgepisode te bepalen."
      }]
    },
    {
      "id" : "EpisodeOfCare.type",
      "path" : "EpisodeOfCare.type",
      "mapping" : [{
        "identity" : "EpisodeOfCareSanFromSIMDBC",
        "map" : "SIMDBC.ZorgType",
        "comment" : "Structuurconversie: de codevelden voor het zorgtype uit de SIM-CSV vormen samen een Coding binnen EpisodeOfCare.type, mits het DBC-zorgtype de zorgepisode inhoudelijk classificeert."
      }]
    },
    {
      "id" : "EpisodeOfCare.patient",
      "path" : "EpisodeOfCare.patient",
      "mapping" : [{
        "identity" : "EpisodeOfCareSanFromSIMDBC",
        "map" : "SIMDBC.Patient",
        "comment" : "Structuurconversie: het patiëntidentificatienummer uit de SIM-CSV-kolom Identificatienummer wordt gebruikt voor de verwijzing naar de patiënt op wie de DBC betrekking heeft."
      }]
    },
    {
      "id" : "EpisodeOfCare.period.start",
      "path" : "EpisodeOfCare.period.start",
      "mapping" : [{
        "identity" : "EpisodeOfCareSanFromSIMDBC",
        "map" : "SIMDBC.OpeningsDatum",
        "comment" : "Structuurconversie: als de DBC-openingsdatum het begin van de zorgepisode aangeeft, wordt OpeningsDatum (date) vastgelegd in period.start (dateTime) met behoud van datumprecisie."
      }]
    },
    {
      "id" : "EpisodeOfCare.period.end",
      "path" : "EpisodeOfCare.period.end",
      "mapping" : [{
        "identity" : "EpisodeOfCareSanFromSIMDBC",
        "map" : "SIMDBC.SluitingsDatum",
        "comment" : "Structuurconversie: als de DBC-sluitingsdatum het einde van de zorgepisode aangeeft, wordt SluitingsDatum (date) vastgelegd in period.end (dateTime) met behoud van datumprecisie."
      }]
    }]
  }
}

```
