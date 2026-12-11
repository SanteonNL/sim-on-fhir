// =====================================================================
// datasets/sb-ibd/sb-ibd.fsh
// The sb-ibd dataset: a reference to its Group requirement and the data
// requirements whose data it releases. One folder per dataset in
// input/fsh/datasets/: <id>.fsh (the DatasetDefinition), DataRequirements.fsh
// and ObservationDefinitions.fsh (what only this dataset uses). Generic
// definitions live in input/fsh/definitions/. Each dataset becomes one
// export on one Group. Generated from this folder: the Group <id>-group, the
// Parameters <id>-export, one profile per resource type (<Id><Resource>,
// derived from the SAN profile) and the page <id>.html.
// =====================================================================

Instance: sb-ibd
InstanceOf: DatasetDefinition
Usage: #definition
Title: "sb-ibd"
Description: "Dataset for adult IBD patients."
* id = "sb-ibd"
* version = "0.1.0"
* title = "sb-ibd"
* description = "Gegevensset voor volwassen patiënten met inflammatoire darmziekten (IBD): verrichtingen (waaronder scopieën), calprotectinemetingen en de Luscii PREMs."

* group = "sb-ibd-group"

* requirement[+] = "k312-scopie"
* requirement[+] = "ibd-calprotectine"
* requirement[+] = "k363-calprotectin-before-scopie"
* requirement[+] = "ibd-feces-consistency"
* requirement[+] = "luscii-prems"

