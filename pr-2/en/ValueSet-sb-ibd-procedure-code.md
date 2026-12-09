# Procedure code (sb-ibd) - SIM on FHIR v0.1.0-snapshot-a762a49

## ValueSet: Procedure code (sb-ibd) 

 **References** 

* [Procedure (sb-ibd)](StructureDefinition-sb-ibd-procedure.md)

### Logical Definition (CLD)

 

### Expansion

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "ValueSet",
  "id" : "sb-ibd-procedure-code",
  "url" : "https://ig.santeon.nl/sim-on-fhir/ValueSet/sb-ibd-procedure-code",
  "version" : "0.1.0-snapshot-a762a49",
  "name" : "SbIbdProcedureCode",
  "title" : "Procedure code (sb-ibd)",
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
  "description" : "Every code the data requirements of dataset sb-ibd ask for on Procedure: the ObservationDefinition codes and the value sets referenced by its Procedure criteria.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "compose" : {
    "include" : [{
      "system" : "urn:oid:2.16.840.1.113883.2.4.3.27.15.5",
      "concept" : [{
        "code" : "034620",
        "display" : "Diagnostische endoscopie van oesofagus, maag en/of duodenum met behulp van flexibele endoscoop, eventueel inclusief biopten of antroduodenale manometrie."
      },
      {
        "code" : "034686",
        "display" : "Diagnostische endoscopie van het colon met behulp van flexibele endoscoop, eventueel inclusief biopten, poliepectomie of colonmanometrie."
      },
      {
        "code" : "034690",
        "display" : "Diagnostische endoscopie alleen van het sigmoïd met behulp van een flexibele endoscoop, inclusief eventuele biopten en poliepectomie."
      },
      {
        "code" : "035582",
        "display" : "Diagnostische laparoscopie, inclusief eventuele proefexcisie(s) (excl. bij vruchtbaarheidsproblematiek, zie 035583)."
      }]
    }]
  }
}

```
