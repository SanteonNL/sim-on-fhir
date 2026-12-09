# Zorgactiviteiten (NZa), fragment - SIM on FHIR v0.1.0-snapshot-03c1ce9

## CodeSystem: Zorgactiviteiten (NZa), fragment 

This Code system is referenced in the definition of the following value sets:

* [Procedure code (sb-ibd)](ValueSet-sb-ibd-procedure-code.md)

-------

 [Description of the above table(s)](http://build.fhir.org/ig/FHIR/ig-guidance/readingIgs.html#terminology). 



## Resource Content

```json
{
  "resourceType" : "CodeSystem",
  "id" : "nza-zorgactiviteit",
  "url" : "urn:oid:2.16.840.1.113883.2.4.3.27.15.5",
  "version" : "0.1.0-snapshot-03c1ce9",
  "name" : "NzaZorgactiviteit",
  "title" : "Zorgactiviteiten (NZa), fragment",
  "status" : "active",
  "experimental" : false,
  "date" : "2026-12-09T10:38:17+00:00",
  "publisher" : "Santeon",
  "contact" : [{
    "name" : "Santeon",
    "telecom" : [{
      "system" : "url",
      "value" : "https://www.santeon.nl"
    }]
  }],
  "description" : "Zorgactiviteiten uit het NZa dbc-pakket, bestand '20260101 Zorgactiviteiten Tabel v20251001.csv' (PUC_801981_22). Omgezet door _syncDefinitions.py. De OID is een aanname. Alleen de codes die de definities gebruiken.",
  "jurisdiction" : [{
    "coding" : [{
      "system" : "urn:iso:std:iso:3166",
      "code" : "NL",
      "display" : "Netherlands"
    }]
  }],
  "caseSensitive" : true,
  "content" : "fragment",
  "count" : 4,
  "property" : [{
    "code" : "effectiveDate",
    "uri" : "http://hl7.org/fhir/concept-properties#effectiveDate",
    "description" : "Eerste ingangsdatum van de code in de NZa-tabel",
    "type" : "dateTime"
  },
  {
    "code" : "retirementDate",
    "uri" : "http://hl7.org/fhir/concept-properties#retirementDate",
    "description" : "Laatste afloopdatum van de code in de NZa-tabel (ontbreekt: nog geldig)",
    "type" : "dateTime"
  },
  {
    "code" : "status",
    "uri" : "http://hl7.org/fhir/concept-properties#status",
    "description" : "active of retired, op de dag van omzetten",
    "type" : "code"
  }],
  "concept" : [{
    "code" : "034620",
    "display" : "Diagnostische endoscopie van oesofagus, maag en/of duodenum met behulp van flexibele endoscoop, eventueel inclusief biopten of antroduodenale manometrie.",
    "designation" : [{
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "Diagnostische endoscopie van oesofagus, maag en/of duodenum met behulp van een flexibele endoscoop, inclusief eventuele biopten."
    }],
    "property" : [{
      "code" : "effectiveDate",
      "valueDateTime" : "2012-01-01"
    },
    {
      "code" : "status",
      "valueCode" : "active"
    }]
  },
  {
    "code" : "034686",
    "display" : "Diagnostische endoscopie van het colon met behulp van flexibele endoscoop, eventueel inclusief biopten, poliepectomie of colonmanometrie.",
    "designation" : [{
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "DIAGN. COLOSCOPIE MET FIBERSC."
    },
    {
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "Diagnostische coloscopie met behulp van fiberscoop, inclusief eventuele proefexcisie(s) en poliepectomie."
    },
    {
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "Diagnostische coloscopie met behulp van fiberscoop, inclusief eventuele proefexcisie(s) en poliepectomie (zie 034691 voor dubbel-ballon-enteroscopie)."
    },
    {
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "Diagnostische endoscopie van het colon met behulp van een flexibele endoscoop, inclusief eventuele biopten en poliepectomie."
    }],
    "property" : [{
      "code" : "effectiveDate",
      "valueDateTime" : "2002-04-01"
    },
    {
      "code" : "status",
      "valueCode" : "active"
    }]
  },
  {
    "code" : "034690",
    "display" : "Diagnostische endoscopie alleen van het sigmoïd met behulp van een flexibele endoscoop, inclusief eventuele biopten en poliepectomie.",
    "designation" : [{
      "use" : {
        "display" : "eerdere NZa-omschrijving"
      },
      "value" : "Diagnostische sigmoidoscopie met behulp van fiberscoop, inclusief eventuele proefexcisie(s) en poliepectomie."
    }],
    "property" : [{
      "code" : "effectiveDate",
      "valueDateTime" : "2002-04-01"
    },
    {
      "code" : "status",
      "valueCode" : "active"
    }]
  },
  {
    "code" : "035582",
    "display" : "Diagnostische laparoscopie, inclusief eventuele proefexcisie(s) (excl. bij vruchtbaarheidsproblematiek, zie 035583).",
    "property" : [{
      "code" : "effectiveDate",
      "valueDateTime" : "2014-01-01"
    },
    {
      "code" : "status",
      "valueCode" : "active"
    }]
  }]
}

```
