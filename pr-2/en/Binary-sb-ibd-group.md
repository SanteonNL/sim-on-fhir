# IBD bij volwassenen (Group sb-ibd) - SIM on FHIR v0.1.0-snapshot-f0eafeb

## Binary: IBD bij volwassenen (Group sb-ibd)

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "sb-ibd-group",
  "title": "IBD bij volwassenen (Group sb-ibd)",
  "description": "**IBD bij volwassenen** (HIX: cohort_sb-ibd_dbc.sql). Alle patiënten van 18 jaar of ouder op het moment van\naanleveren met een geldige DOT (niet vervallen) met zorgtype 11 of 21, geopend op of na 01-01-2018, en:\n\n- 0313 Interne Geneeskunde met diagnose 922 of 923 (internist met specialisatie maag-darm-leverziekten); of\n- 0318 Maag-Darm-Leverziekten met diagnose 601 of 602.\n\nDe startdatum 01-01-2018 is bewust niet dynamisch.\n\n**Nog niet in deze definitie** (staat wel in de cohortbeschrijving van de query):\n\n- *IBD bij kinderen*: een Paris-classificatie (Crohn of CU) op of na 01-01-2020 én een DOT 0316\n  Kindergeneeskunde met diagnose 3303, 3308, 3311, 3314, 3315 of 3399, zonder leeftijdsgrens. Dit is een\n  tweede, alternatieve tak (OF); een Group met member-filters kent alleen EN.\n- *ZBJ_IBD*: patiënten met een CarePlan-categorie ZBJ_IBD gestart op of na 01-01-2018 (alleen in de\n  toelichting van de query, niet in de SQL zelf).",
  "version": "0.1.0",
  "criteria": [
    {
      "resource": "Patient",
      "param": [
        {
          "name": "birthdate",
          "value": "le{today-18y}"
        }
      ]
    },
    {
      "resource": "EpisodeOfCare",
      "param": [
        {
          "name": "type",
          "coding": [
            {
              "code": "11",
              "system": "https://declaratie.nza.nl/zorgtype",
              "display": "Reguliere zorg"
            },
            {
              "code": "21",
              "system": "https://declaratie.nza.nl/zorgtype",
              "display": "Vervolg"
            }
          ]
        },
        {
          "name": "status",
          "value": "active,finished"
        },
        {
          "name": "date",
          "value": "ge2018-01-01"
        },
        {
          "name": "condition:Condition.code",
          "coding": [
            {
              "code": "922",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.4.313",
              "display": "Crohn"
            },
            {
              "code": "923",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.4.313",
              "display": "Colitis ulcerosa"
            },
            {
              "code": "601",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.4.318",
              "display": "Morbus Crohn"
            },
            {
              "code": "602",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.4.318",
              "display": "Colitis ulcerosa"
            }
          ]
        }
      ]
    }
  ],
  "postFilter": [
    {
      "description": "De DOT moet op of na 01-01-2018 geopend zijn. Een FHIR-datumzoekactie op EpisodeOfCare.period (`date=ge2018-01-01`) selecteert elke DOT die 2018 of later overlapt, dus ook een DOT die eerder begon; de begindatum wordt daarom na de query gecontroleerd.",
      "expression": "EpisodeOfCare.period.start >= @2018-01-01"
    }
  ]
}

```



## Resource Binary Content

application/fhir+json:

```
{snip}
```
