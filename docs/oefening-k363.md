# Oefening: modelleer indicator K3.6.3

Met deze oefening testen we of je de [modelleerworkflow](modelleerworkflow.md) zelfstandig kunt volgen. Je bepaalt welke gegevens K3.6.3 nodig heeft en modelleert ontbrekende velden en mappings **direct in de SIM Logical Models**. Daarna vergelijk je jouw keuzes met de bestaande uitwerking. Reken op ongeveer een uur voor de uitwerkingen.

**K3.6.3** gaat over patiënten met een scopie bij wie in de 90 dagen ervoor een calprotectinemeting is gedaan (dataset `sb-ibd`).

## Kies je variant

| | **A. Op de laptop** (met installatie) | **B. Op afstand** (in de browser) |
|---|---|---|
| Waar | VS Code op de laptop van Cassandra, branch `feature/cb-ibd-ig` | [vscode.dev, branch `feature/cb-ibd-ig`](https://vscode.dev/github/SanteonNL/sim-on-fhir/tree/feature/cb-ibd-ig) |
| Nodig | Niets, alles is geïnstalleerd | Een GitHub-account met toegang tot de repository |
| Workflowstappen | 1 tot en met 3. Stap 4 en 5 werken we uit als er tijd over is. **In stap 5 draai je alleen `py -3 _generateFromDefinitions.py` en `sushi .`.** De IG-build sla je over, die duurt te lang. | 1 tot en met 3. Stap 4 en 5 werken we uit als er tijd over is. **Stap 5 (genereren) sla je over**, die kan niet in de browser. |
| Bestanden aanpassen | Ja | Ja |
| Committen | **Nee** | **Nee.** Een commit gaat direct naar de gedeelde branch. |
| Feedback | Samen bespreken | Samen bespreken/opsturen naar Cassandra |
| Afsluiten | Discard All Changes | Discard All Changes |

## 1. Voorbereiden

Open **Source Control** (`Ctrl+Shift+G`) en controleer dat er geen wijzigingen
staan. Verwijder de bestaande uitwerking:

- In `input/fsh/sim/` alle SIM-elementen die de K3.6.3-velden leveren uit de Logical Models. Gebruik Mapping 3 om de bijbehorende SIM-elementen te vinden. Eén FHIR-veld kan uit meerdere SIM-elementen zijn opgebouwd.

**Welke velden?** Welke gegevens K3.6.3 nodig heeft, staat in de [indicatordefinitie K3.6.3 in HipsETL](https://dev.azure.com/SanteonNL/Santeon/_git/HipsETL?version=GBfeature/sh_indicator_specs_ibd&path=/indicatoren/definities/sb-ibd/K3.6.3.yaml). De bijbehorende FHIR-velden staan onder `element` in `Instance: req-k363-calprotectin-before-scopie` in `input/fsh/definitions/DataRequirements.fsh`:

| Resource | FHIR-velden |
|---|---|
| Procedure | `code` (scopiecode, inclusief NZa-codering), `performed[x]` (start van de scopie), `subject` (patiënt), `performer` (uitvoerder), `basedOn` (verwijzing naar de aanvraag) |
| Observation | `code` (soort meting), `effective[x]` (meetmoment), `subject` (patiënt) |

Verwijder per gevonden SIM-element de elementdefinitie, de bijbehorende regels en de regels voor dat element in mappings 1, 2 en 3.
Laat `PatientIdentificatienummer` (`subject`) staan: alle Logical Models en indicatoren gebruiken dat element.


## 2. Uitwerken in de repo

Open de [indicatordefinitie K3.6.3 in HipsETL](https://dev.azure.com/SanteonNL/Santeon/_git/HipsETL?version=GBfeature/sh_indicator_specs_ibd&path=/indicatoren/definities/sb-ibd/K3.6.3.yaml).

Volg stap 1 tot en met 3 in [modelleerworkflow](modelleerworkflow.md).

1. **Bepaal de gegevensbehoefte voor K3.6.3.**
2. **Kies per gegeven het logische bouwblok en modelleer de ontbrekende elementen in het juiste Logical Model.** Leg per element de definitie en de drie mappings vast.
3. **Controleer het FHIR-profiel.**

De gewijzigde Logical Models zijn je uitwerking.

### 2.1 Als er tijd over is: technische uitwerking

Volg workflowstap 4. Verwijder tijdelijk onderstaande onderdelen en werk ze opnieuw uit op basis van jouw model:

- In `input/fsh/definitions/DataRequirements.fsh` het blok `Instance: req-k363-calprotectin-before-scopie`.
- In `input/fsh/definitions/ObservationDefinitions.fsh` het blok `Instance: od-calprotectin`.
- In `input/fsh/datasets/sb-ibd.fsh` de regel `* requirement[+] = "k363-calprotectin-before-scopie"`.

Volg daarna workflowstap 5 zoals in de tabel bij je variant staat. Vergelijk via **Source Control** je uitwerking met de bestaande.

## 3. Vergelijken en feedback

Open de gewijzigde Logical Models in **Source Control**. Bekijk de DataRequirement voor K3.6.3. Kan de indicator met jouw model dezelfde selectie maken?

1. **Uitvoerbaarheid** Bij welke stap kon je zelfstandig verder en waar liep je vast?
2. **Modelkeuze** Welk veld vroeg de meeste afweging? Hoe hielp de GBB bij het kiezen van het bouwblok of de mapping?
3. **Verschillen** Waar wijkt jouw uitwerking af? Welke keuze past volgens jou beter bij de betekenis van het gegeven en waarom?
4. **Workflow** Welke uitleg miste je, kan duidelijker of korter? Noem de stap.
5. **Tijd** Hoe lang duurde het modelleren? Vermeld de eventuele technische uitwerking apart.

## 4. Afsluiten

Bespreek de uitwerkingen en relevante verschillen met elkaar. **Commit niet.** Sluit na de bespreking of verzending af met **Source Control** → `...` → **Discard All Changes**. Dit wist je uitwerking definitief.