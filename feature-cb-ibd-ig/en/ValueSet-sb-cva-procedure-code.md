# Procedure code (sb-cva) - SIM on FHIR v0.1.0-snapshot-f2f42d0

## ValueSet: Procedure code (sb-cva) 

 **References** 

* [Procedure (sb-cva)](StructureDefinition-sb-cva-procedure.md)

### Logical Definition (CLD)

 

### Expansion

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "ValueSet",
  "id" : "sb-cva-procedure-code",
  "url" : "https://ig.santeon.nl/sim-on-fhir/ValueSet/sb-cva-procedure-code",
  "version" : "0.1.0-snapshot-f2f42d0",
  "name" : "SbCvaProcedureCode",
  "title" : "Procedure code (sb-cva)",
  "status" : "draft",
  "experimental" : false,
  "date" : "2026-12-10T13:57:37+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Every code the data requirements of dataset sb-cva ask for on Procedure: the ObservationDefinition codes and the value sets referenced by its Procedure criteria.",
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
        "code" : "410024004"
      },
      {
        "code" : "582101000119108"
      },
      {
        "code" : "433111008"
      },
      {
        "code" : "417986000"
      },
      {
        "code" : "417936006"
      },
      {
        "code" : "77381000146102"
      },
      {
        "code" : "397046001"
      },
      {
        "code" : "43748006"
      }]
    }]
  }
}

```
