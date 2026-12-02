# K3.6.3 Calprotectine voor scopie - SIM on FHIR v0.1.0-snapshot-0e66779

## Binary: K3.6.3 Calprotectine voor scopie

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "k363-calprotectin-before-scopie",
  "title": "K3.6.3 Calprotectine voor scopie",
  "description": "Percentage volwassen IBD-patiënten met een scopie bij wie binnen 90 dagen vóór een scopie ten minste één fecaal calprotectinemeting is gedaan.",
  "version": "0.1.0",
  "criteria": [
    {
      "resource": "Procedure",
      "param": [
        {
          "name": "code",
          "coding": [
            {
              "code": "034620",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.5",
              "display": "Diagnostische endoscopie van oesofagus, maag en/of duodenum met behulp van flexibele endoscoop, eventueel inclusief biopten of antroduodenale manometrie."
            },
            {
              "code": "034686",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.5",
              "display": "Diagnostische endoscopie van het colon met behulp van flexibele endoscoop, eventueel inclusief biopten, poliepectomie of colonmanometrie."
            },
            {
              "code": "034690",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.5",
              "display": "Diagnostische endoscopie alleen van het sigmoïd met behulp van een flexibele endoscoop, inclusief eventuele biopten en poliepectomie."
            },
            {
              "code": "035582",
              "system": "urn:oid:2.16.840.1.113883.2.4.3.27.15.5",
              "display": "Diagnostische laparoscopie, inclusief eventuele proefexcisie(s) (excl. bij vruchtbaarheidsproblematiek, zie 035583)."
            }
          ]
        },
        {
          "name": "date",
          "value": "ge2018-01-01"
        }
      ],
      "element": [
        "code",
        "performed[x]",
        "subject",
        "performer",
        "basedOn"
      ]
    },
    {
      "resource": "Observation",
      "param": [
        {
          "name": "code",
          "value": "{od:od-calprotectin.code}"
        },
        {
          "name": "date",
          "value": "ge2017-10-03"
        }
      ],
      "element": [
        "code",
        "effective[x]",
        "subject"
      ]
    }
  ],
  "postFilter": [
    {
      "description": "A calprotectin measurement counts only when it falls within the 90 days up to and including the start of a scopie of the same patient. A date relation between two resources cannot be expressed in a FHIR search.",
      "expression": "Observation.effective >= Procedure.performed.start - 90 days and Observation.effective <= Procedure.performed.start and Observation.subject = Procedure.subject"
    }
  ]
}

```



## Resource Binary Content

application/fhir+json:

```
{snip}
```
