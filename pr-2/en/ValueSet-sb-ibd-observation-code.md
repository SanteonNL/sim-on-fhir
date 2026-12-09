# Observation code (sb-ibd) - SIM on FHIR v0.1.0-snapshot-a762a49

## ValueSet: Observation code (sb-ibd) 

 **References** 

* [Observation (sb-ibd)](StructureDefinition-sb-ibd-observation.md)

### Logical Definition (CLD)

 

### Expansion

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "ValueSet",
  "id" : "sb-ibd-observation-code",
  "url" : "https://ig.santeon.nl/sim-on-fhir/ValueSet/sb-ibd-observation-code",
  "version" : "0.1.0-snapshot-a762a49",
  "name" : "SbIbdObservationCode",
  "title" : "Observation code (sb-ibd)",
  "status" : "draft",
  "experimental" : false,
  "date" : "2026-12-09T10:22:14+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Every code the data requirements of dataset sb-ibd ask for on Observation: the ObservationDefinition codes and the value sets referenced by its Observation criteria.",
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
        "code" : "38445-3",
        "display" : "Calprotectin [Mass/volume] in Stool"
      }]
    }]
  }
}

```
