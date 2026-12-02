# Observation codes (SAN) - SIM on FHIR v0.1.0-snapshot-99c2b9f

## ValueSet: Observation codes (SAN) 

 **References** 

* [Algemene meting (model)](StructureDefinition-SIMAlgemeneMeting.md)

### Logical Definition (CLD)

 

### Expansion

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "ValueSet",
  "id" : "observation-codes-san",
  "url" : "https://ig.santeon.nl/sim-on-fhir/ValueSet/observation-codes-san",
  "version" : "0.1.0-snapshot-99c2b9f",
  "name" : "ObservationCodesSan",
  "title" : "Observation codes (SAN)",
  "status" : "draft",
  "experimental" : false,
  "date" : "2026-12-02T10:08:30+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Alle codes van de ObservationDefinitions (input/fsh/definitions/ObservationDefinitions.fsh): de toegestane Observation.code-waarden van ObservationSan.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "compose" : {
    "include" : [{
      "system" : "http://snomed.info/sct",
      "concept" : [{
        "code" : "228273003",
        "display" : "Finding relating to alcohol drinking behavior (finding)"
      }]
    },
    {
      "system" : "http://loinc.org",
      "concept" : [{
        "code" : "38445-3",
        "display" : "Calprotectin [Mass/volume] in Stool"
      },
      {
        "code" : "72089-6",
        "display" : "Total score NIH Stroke Scale"
      },
      {
        "code" : "72166-2",
        "display" : "Tobacco smoking status"
      }]
    }]
  }
}

```
