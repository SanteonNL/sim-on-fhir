# Oefening: werk indicator K3.6.3 uit

Met deze oefening testen we of de [modelleerworkflow](modelleerworkflow.md)
zonder hulp uit te voeren is. K3.6.3 staat al in de repository. Je haalt die
uitwerking eerst weg, werkt de indicator zelf opnieuw uit en bespreekt daarna
het verschil. Reken op ongeveer een uur.

**K3.6.3:** percentage patiënten met een scopie bij wie in de 90 dagen ervoor
een calprotectinemeting is gedaan (dataset `sb-ibd`).

## Kies je variant

| | **A. Op de laptop** (met installatie) | **B. Op afstand** (in de browser) |
|---|---|---|
| Waar | VS Code op de laptop van Cassandra, branch `feature/cb-ibd-ig` | [vscode.dev, branch `feature/cb-ibd-ig`](https://vscode.dev/github/SanteonNL/sim-on-fhir/tree/feature/cb-ibd-ig) |
| Nodig | Niets, alles is geïnstalleerd | Een GitHub-account met toegang tot de repository |
| Workflowstappen | 1 tot en met 4. **In stap 4 draai je alleen `py -3 _generateFromDefinitions.py`.** De IG-build sla je over, die duurt te lang. | 1 tot en met 3. **Stap 4 (genereren) sla je over**, die kan niet in de browser. |
| Bestanden aanpassen | Ja | Ja |
| Committen | **Nee** | **Nee.** Een commit gaat direct naar de gedeelde branch. |
| Feedback | Samen bespreken | Antwoorden op de vragen naar Cassandra sturen |
| Afsluiten | Discard All Changes | Discard All Changes |

## 1. Voorbereiden

Open **Source Control** (`Ctrl+Shift+G`) en controleer dat er geen wijzigingen
staan. Verwijder daarna de bestaande uitwerking:

- `input/fsh/definitions/DataRequirements.fsh`: het hele blok `Instance: req-k363-calprotectin-before-scopie`.
- `input/fsh/definitions/ObservationDefinitions.fsh`: het hele blok `Instance: od-calprotectin`.
- `input/fsh/datasets/sb-ibd.fsh`: de regel `* requirement[+] = "k363-calprotectin-before-scopie"`.

## 2. Uitwerken

Volg de [modelleerworkflow](modelleerworkflow.md): **variant A** stap 1 tot en
met 4, **variant B** stap 1 tot en met 3. Je hebt geen andere uitleg nodig. Loop
je vast, noteer dan waar en waarom en ga zo goed mogelijk door. Juist dat is de
feedback die we zoeken.

De indicatordefinitie (stap 1) staat in HipsETL nog op een featurebranch. Open hem in de browser:
[K3.6.3.yaml op `feature/sh_indicator_specs_ibd`](https://dev.azure.com/SanteonNL/Santeon/_git/HipsETL?version=GBfeature/sh_indicator_specs_ibd&path=/indicatoren/definities/sb-ibd/K3.6.3.yaml).

## 3. Vergelijken en feedback

Klik in **Source Control** op een gewijzigd bestand. Links zie je de bestaande
uitwerking, rechts die van jou. Begin met de bestanden in
`input/fsh/definitions/`, `input/fsh/datasets/` en `input/fsh/sim/`. Bij
variant A staan er ook wijzigingen in `generated/` en `pagecontent/`, die komen van de generator.

Beantwoord de vragen. Bij variant A bespreek je ze samen, bij variant B stuur je ze naar Cassandra.

1. **Uitvoerbaar?** Kon je de oefening zonder hulp afronden? Zo nee, bij welke stap liep je vast?
2. **Onduidelijk:** welke zin, tabel of term in de workflow was onduidelijk? Noem het stapnummer.
3. **Ontbrekend:** welke informatie moest je ergens anders zoeken?
4. **Overbodig:** wat kan weg of korter?
5. **Verschillen:** waar wijkt jouw uitwerking af, en welke vind je beter?
6. **Tijd:** hoe lang heb je erover gedaan?

## 4. Afsluiten

Kies in **Source Control** `...` → **Discard All Changes**. Bij variant A zet
je zo alles terug voor de volgende collega. Dit wist jouw uitwerking
definitief, dus doe het pas na de bespreking of nadat je je antwoorden hebt verstuurd.
