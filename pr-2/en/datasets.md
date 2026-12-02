# Datasets - SIM on FHIR v0.1.0-snapshot-99c2b9f

## Datasets

### Datasets

Each dataset is exported on its own Group and has its own generated profiles, derived from the hand-written SAN profiles. Its definition, Group, data requirements, post-query filters, profiles and resolved export request are on its page. How the definitions work is described under [Data requirements](data-requirements.md).

| | | | | |
| :--- | :--- | :--- | :--- | :--- |
| [sb-cva](sb-cva.md) | 0.1.0 | 3 | 2 | [SbCvaObservation](StructureDefinition-sb-cva-observation.md),[SbCvaProcedure](StructureDefinition-sb-cva-procedure.md),[SbCvaQuestionnaireResponse](StructureDefinition-sb-cva-questionnaireresponse.md),[SbCvaPatient](StructureDefinition-sb-cva-patient.md) |
| [sb-ibd](sb-ibd.md) | 0.1.0 | 3 | 2 | [SbIbdProcedure](StructureDefinition-sb-ibd-procedure.md),[SbIbdObservation](StructureDefinition-sb-ibd-observation.md),[SbIbdQuestionnaireResponse](StructureDefinition-sb-ibd-questionnaireresponse.md) |

#### Data requirements in use

| | | | |
| :--- | :--- | :--- | :--- |
| [Alcoholgebruik vastgelegd](Binary-alcohol-status-recorded.md) | 0.1.0 | - | **none** |
| [Acute CVA-verrichtingen](Binary-cva-acute-procedures.md) | 0.1.0 | - | [sb-cva](sb-cva.md) |
| [NIHSS bij CVA](Binary-cva-nihss.md) | 0.1.0 | - | [sb-cva](sb-cva.md) |
| [K3.1.2 Scopie](Binary-k312-scopie.md) | 0.1.0 | - | [sb-ibd](sb-ibd.md) |
| [K3.6.3 Calprotectine voor scopie](Binary-k363-calprotectin-before-scopie.md) | 0.1.0 | [K3.1.2 Scopie](Binary-k312-scopie.md) | [sb-ibd](sb-ibd.md) |
| [Luscii PREMs](Binary-luscii-prems.md) | 0.1.0 | - | [sb-cva](sb-cva.md),[sb-ibd](sb-ibd.md) |
| [CVA bij volwassenen (Group sb-cva)](Binary-sb-cva-group.md) | 0.1.0 | - | [sb-cva](sb-cva.md)(Group) |
| [IBD bij volwassenen (Group sb-ibd)](Binary-sb-ibd-group.md) | 0.1.0 | - | [sb-ibd](sb-ibd.md)(Group) |

-------

#### External definitions

ValueSets and Questionnaires maintained outside this repository and pinned in `external-definitions.yaml`. `_syncDefinitions.py check` compares each pin with its source.

| | | | | |
| :--- | :--- | :--- | :--- | :--- |
| [careplan-category](http://decor.nictiz.nl/fhir/ValueSet/2.16.840.1.113883.2.4.3.11.60.124.11.140--20240925070229) | ValueSet | decor | 2024-09-25T07:02:29 | downloaded in the build |
| [alcohol-use-status](http://decor.nictiz.nl/fhir/ValueSet/2.16.840.1.113883.2.4.3.11.60.40.2.7.3.2--20200901000000) | ValueSet | decor | 2020-09-01T00:00:00 | downloaded in the build |
| [smoking-status-nts](http://snomed.info/sct?fhir_vs=ecl/%3C%3C%2077176002%20OR%20%3C%3C%208392000%20OR%20%3C%3C%208517006) | ValueSet | nts | not versioned (implicit) | reference only (not downloadable) |
| [luscii-prems](http://decor.nictiz.nl/fhir/Questionnaire/2.16.840.1.113883.2.4.3.11.60.124.27.62--20250714064425) | Questionnaire | decor | 2025-07-14T06:44:25 | downloaded in the build |

