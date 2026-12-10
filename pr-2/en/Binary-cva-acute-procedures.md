# Acute CVA-verrichtingen - SIM on FHIR v0.1.0-snapshot-ebc5df9

## Binary: Acute CVA-verrichtingen

```

{
  "resourceType": "https://ig.santeon.nl/sim-on-fhir/StructureDefinition/data-requirement-definition",
  "id": "cva-acute-procedures",
  "title": "Acute CVA-verrichtingen",
  "description": "Inbrengen blaaskatheter, blaaskatheter, CTA van hoofd, CT perfusie van hersenen, CTA van aorta en carotis, MRA van hoofd, IVT, IAT. Bron: HipsETL dataset_sb-cva.yaml, Verrichting (VerrichtingTypeCodeSnomedCT). De codes staan inline; ze komen in de gegenereerde code value set van sb-cva.",
  "version": "0.1.0",
  "criteria": [
    {
      "resource": "Procedure",
      "param": [
        {
          "name": "code",
          "value": "http://snomed.info/sct|410024004,http://snomed.info/sct|582101000119108,http://snomed.info/sct|433111008,http://snomed.info/sct|417986000,http://snomed.info/sct|417936006,http://snomed.info/sct|77381000146102,http://snomed.info/sct|397046001,http://snomed.info/sct|43748006"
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
