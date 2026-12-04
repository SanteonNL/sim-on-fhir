# Observation code (sb-cva) - SIM on FHIR v0.1.0-snapshot-e8e894c

## ValueSet: Observation code (sb-cva) 

 **References** 

* [Observation (sb-cva)](StructureDefinition-sb-cva-observation.md)

### Logical Definition (CLD)

 

### Expansion

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "ValueSet",
  "id" : "sb-cva-observation-code",
  "url" : "https://ig.santeon.nl/sim-on-fhir/ValueSet/sb-cva-observation-code",
  "version" : "0.1.0-snapshot-e8e894c",
  "name" : "SbCvaObservationCode",
  "title" : "Observation code (sb-cva)",
  "status" : "draft",
  "experimental" : false,
  "date" : "2026-12-04T12:01:34+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Every code the data requirements of dataset sb-cva ask for on Observation: the ObservationDefinition codes and the value sets referenced by its Observation criteria.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "compose" : {
    "include" : [{
      "system" : "http://loinc.org",
      "concept" : [{
        "code" : "72089-6",
        "display" : "Total score NIH Stroke Scale"
      }]
    }]
  }
}

```
