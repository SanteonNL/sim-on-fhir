# K3.1.2 Scopie - SIM on FHIR v0.1.0-snapshot-f2f42d0

## Binary: K3.1.2 Scopie

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "k312-scopie",
  "title": "K3.1.2 Scopie",
  "description": "Aantal volwassen IBD-patiënten met een scopie-verrichting vanaf 2018. Alleen de NZa-scopiecodes 034620, 034686, 034690 en 035582; de codes staan inline.",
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
        "subject"
      ]
    }
  ]
}

```



## Resource Binary Content

application/fhir+json:

```
{snip}
```
