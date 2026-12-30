# Packaging — TypR

Le seul gestionnaire de paquets alimenté par la release est Homebrew : voir
[`homebrew/README.md`](homebrew/README.md).

Sur Windows, le canal est `irm …/install.ps1 | iex` (voir `install/README.md`) :
il télécharge l'archive de la GitHub Release et en vérifie l'empreinte, sans
dépendre d'aucun dépôt tiers.

## Canaux retirés

**WinGet**, retiré après la v0.6.2. Il passait par une pull request vers
`microsoft/winget-pkgs`, depuis un fork personnel à garder synchronisé, avec une
revue par des mainteneurs extérieurs. Chaque release pouvait échouer pour une
raison étrangère au dépôt.

**Scoop**, retiré après la v0.7.1. Le bucket n'a jamais reçu de manifeste : à la
v0.7.0, le binaire installé par Scoop ne démarrait pas, et le job s'arrêtait
avant la publication. `install.ps1` couvre le même besoin.
