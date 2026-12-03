# Plan — commande `typr upgrade`

> État des lieux au 2026-12-02, dépôt `develop`, version `0.6.2`.
> Ce document est un plan de travail ; il ne décrit pas du code déjà écrit.
> Les décisions d'architecture à enregistrer sont listées en fin de document
> (`typr decision`), conformément à `CLAUDE.md`.

## 1. Objectif

Ajouter une commande explicite qui remplace le binaire `typr` en cours
d'exécution par une version publiée sur
<https://github.com/we-data-ch/typr/releases> :

- la dernière **stable** par défaut ;
- une **prerelease** avec `--channel beta` ;
- un **tag précis** avec `--version vX.Y.Z` (montée ou descente de version) ;
- un mode **lecture seule** (`--check`, `--dry-run`) pour CI et vérification.

### Non-objectifs

- Pas de mise à jour automatique ni de vérification en arrière-plan à chaque
  lancement : le réseau reste quelque chose que l'utilisateur déclenche.
- Pas de mise à jour des extensions VS Code / RStudio, du paquet R, de l'image
  Docker ou des canaux Homebrew/Scoop : chacun a son gestionnaire.
- Pas de compilation locale : on ne télécharge que des artefacts publiés.
- Pas de signature cryptographique dans cette itération (voir §9).

## 2. Ce qui existe déjà (à réutiliser)

| Élément | Emplacement | Réutilisation |
|---|---|---|
| Téléchargement par `curl` + `tar`, sans crate HTTP | `crates/typr-cli/src/toolchain/setup.rs` (`curl`, `unpacker`, `sha256_file`, `digest_matches`) | À extraire dans un module partagé |
| Vérification SHA-256 et choix des artefacts | `install/install.sh` (§Version, §SHA-256, §Cible) | Même sémantique, même `checksums.txt` |
| Résolution de version | `install/install.sh` (`--version`, `--channel`) | Mêmes noms d'options |
| Assets publiés | `.github/workflows/release.yml` | `typr-vX.Y.Z-<triple>.tar.gz` / `.zip`, `checksums.txt` |
| `sha2`, `serde_json` | `crates/typr-cli/Cargo.toml` | Déjà présents |
| Confirmation interactive + `--yes` | `setup.rs::confirm` | Même comportement (refus si non-TTY sans `--yes`) |

Les releases publient aujourd'hui, par tag :

```
checksums.txt
typr-v0.6.2-x86_64-unknown-linux-musl.tar.gz   (contient typr)
typr-v0.6.2-x86_64-unknown-linux-gnu.tar.gz
typr-v0.6.2-aarch64-unknown-linux-musl.tar.gz
typr-v0.6.2-aarch64-unknown-linux-gnu.tar.gz
typr-v0.6.2-x86_64-apple-darwin.tar.gz
typr-v0.6.2-aarch64-apple-darwin.tar.gz
typr-v0.6.2-x86_64-pc-windows-msvc.zip          (contient typr.exe)
typr-v0.6.2-aarch64-pc-windows-msvc.zip
```

## 3. Interface utilisateur

```text
typr upgrade [OPTIONS]

  --check                 n'installe rien ; indique si une mise à jour existe
  --dry-run               résout la version et affiche le plan, sans télécharger
  --version <TAG>         installe ce tag précis (v facultatif)
  --channel <stable|beta> canal visé (défaut : stable)
  -y, --yes               ne pas demander confirmation (CI)
  --force                 outrepasser les refus de canal géré / build local
  -h, --help
```

Exemples de sortie :

```text
$ typr upgrade --check
typr 0.6.2 (stable) — à jour.

$ typr upgrade --check
typr 0.6.2 (stable) — mise à jour disponible : 0.6.3
  typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz

$ typr upgrade
TypR v0.6.3 (actuel 0.6.2)
  cible   x86_64-unknown-linux-musl
  artefact typr-v0.6.3-x86_64-unknown-linux-musl.tar.gz
  dossier /home/fabrice/.local/bin
Télécharger et remplacer /home/fabrice/.local/bin/typr ? [y/N] y
→ SHA-256 vérifié
→ /home/fabrice/.local/bin/typr remplacé (0.6.2 → 0.6.3)
```

Codes de sortie proposés :

| Code | Sens |
|---|---|
| 0 | à jour, ou mise à jour réussie |
| 1 | mise à jour disponible en mode `--check` (ce n'est pas une erreur) |
| 2 | échec réel : réseau, SHA-256, permissions, canal géré refusé |

> À valider : `--version` comme nom d'option (comme `install.sh`) alors que
> clap réserve déjà `--version` au niveau racine. Sans `propagate_version`,
> clap accepte un `--version` propre à la sous-commande, mais le test doit le
> confirmer ; sinon basculer sur `--to <TAG>`.

## 4. Résolution de la version et de l'artefact

### 4.1 Source

API GitHub (JSON, déjà `serde_json` dans `setup.rs`), en-têtes
`Accept: application/vnd.github+json`, `User-Agent: typr-upgrade`,
`X-GitHub-Api-Version: 2022-11-28` :

| Cas | Endpoint |
|---|---|
| stable | `GET /repos/we-data-ch/typr/releases/latest` |
| beta | `GET /repos/we-data-ch/typr/releases?per_page=30` → première `prerelease == true` |
| tag précis | `GET /repos/we-data-ch/typr/releases/tags/vX.Y.Z` |

Une réponse 404 sur un tag précis = « ce tag n'existe pas », message explicite.
Un 403 de rate-limit (60 req/h/IP non authentifié) doit être expliqué et non
confondu avec une panne réseau. Aucun jeton n'est requis dans cette itération ;
`GITHUB_TOKEN` pourra être lu plus tard si le besoin apparaît.

### 4.2 Comparaison

- Version courante : `env!("CARGO_PKG_VERSION")` dans `typr-cli` (source
  unique : `[workspace.package] version`).
- Ajouter `semver = "1"` aux dépendances workspace (déjà présent dans
  `Cargo.lock` en transitif) ; parser le tag après retrait du `v`.
- Comparer avec l'ordre semver, prerelease incluse.
- Si la version courante est **supérieure** à la cible et que `--version`
  n'est pas explicite : ne rien faire (« build local plus récent »).
- Si `--version` est explicite et inférieur : descente de version autorisée,
  avec confirmation qui le dit clairement.

### 4.3 Triplet et nom d'artefact

Le binaire qui tourne connaît sa propre cible, contrairement à `install.sh`
qui doit deviner avec `uname`. Utiliser `std::env::consts::{OS, ARCH}` et
`cfg!(target_env)` :

| OS | ARCH | `target_env` | Triple | Extension |
|---|---|---|---|---|
| `linux` | `x86_64` / `aarch64` | `musl` | `<arch>-unknown-linux-musl` | `.tar.gz` |
| `linux` | `x86_64` / `aarch64` | `gnu` | `<arch>-unknown-linux-gnu` | `.tar.gz` |
| `macos` | `x86_64` / `aarch64` | — | `<arch>-apple-darwin` | `.tar.gz` |
| `windows` | `x86_64` / `aarch64` | `msvc` | `<arch>-pc-windows-msvc` | `.zip` |

Nom : `typr-{tag}-{triple}.{ext}` — le **tag conserve son `v`** (c'est ce que
publie `release.yml`). Cible inconnue → refus explicite, pas de fallback
silencieux.

## 5. Intégrité et installation

### 5.1 Vérification

1. Télécharger `<download_base>/<tag>/checksums.txt`.
2. Extraire la ligne dont le **nom de fichier est exactement** l'artefact
   (pas de regex : `sha256sum` produit `<hash>  <nom>` ou `<hash> *<nom>`).
3. Refuser une ligne absente, un hash qui n'est pas 64 hexadécimaux, ou une
   ligne dupliquée.
4. Télécharger l'artefact, calculer son SHA-256 (`sha2`), comparer.
5. Si l'API expose un `digest` `sha256:…` pour l'asset, le comparer **en plus**
   (défense en profondeur), sans en dépendre : `checksums.txt` reste la source
   de vérité, comme pour `install.sh`, Homebrew et Scoop.

TLS est assuré par `curl` (mêmes variables d'environnement proxy que le reste
de la machine). Ne pas ajouter `reqwest` : `setup.rs` documente déjà le choix de
`curl`/`tar` pour éviter une pile HTTP complète.

### 5.2 Remplacement atomique

1. En mode installation seulement (`--check` et `--dry-run` n'écrivent rien),
   vérifier que le dossier du binaire courant est inscriptible **avant** de
   télécharger ; sinon, message avec `TYPR_INSTALL_DIR` et le script
   d'installation.
2. Décompresser dans un dossier temporaire **frère** du binaire
   (`.typr-upgrade-<pid>`), pour garantir le même système de fichiers et un
   `rename` atomique.
3. Vérifier que l'archive contient exactement `typr` (ou `typr.exe`), le rendre
   exécutable (`0755`).
4. Sanity check : exécuter `<nouveau> --version` et vérifier que la version
   correspond au tag (le format actuel est `typr-cli 0.6.2`). Un binaire qui ne
   démarre pas (mauvaise architecture) ou qui annonce une autre version est
   refusé, l'ancien binaire reste en place.
5. **Unix** : `rename(nouveau, courant)` remplace atomiquement, y compris
   pendant l'exécution. `fsync` du fichier puis du dossier après le rename.
6. **Windows** : on ne peut pas écraser un `.exe` en cours d'exécution, mais on
   peut le **renommer**. Séquence :
   `rename(courant, courant.old-<pid>.exe)` puis `rename(nouveau, courant)` ;
   en cas d'échec de la seconde étape, restaurer le backup. Nettoyer les
   `*.old-*.exe` résiduels au début de chaque `upgrade`.
   Un antivirus peut verrouiller le fichier : message avec le chemin du backup.
7. Supprimer le dossier temporaire dans tous les cas (succès, erreur, Ctrl-C).

### 5.3 Canaux gérés et builds locaux

Remplacer le binaire d'un autre gestionnaire de paquets est une mauvaise
action, silencieuse et non réversible par ce gestionnaire. Refuser par défaut,
sauf `--force`, avec la bonne commande affichée :

| Chemin du binaire courant | Diagnostic | Commande conseillée |
|---|---|---|
| `.../.cargo/bin/typr` | Cargo | `cargo install typr --force` |
| `.../Cellar/typr/...`, `.../homebrew/...` | Homebrew | `brew upgrade we-data-ch/typr/typr` |
| `.../scoop/apps/typr/...` | Scoop | `scoop update typr` |
| `.../mise/installs/typr/...` | mise | `mise upgrade typr` |
| `.../asdf/installs/typr/...` | asdf | `asdf install typr latest` |
| `/.dockerenv` présent | Docker | `docker pull fabricehategekimana/typr:latest` |
| chemin contient `/target/debug/` ou `/target/release/` | build local | `cargo build --release` / `cargo install --path .` |
| autre chemin système (`/usr/bin`, etc.) | inconnu | refus + `--force` |

`current_exe()` doit être canonicalisé : si `~/.local/bin/typr` est un lien
symbolique vers un fichier versionné, on remplace la **cible**, pas le lien.

## 6. Architecture du code

Arborescence proposée :

```
crates/typr-cli/src/
  download.rs            (nouveau)  curl, unpacker, sha256_file, checksums
  upgrade/
    mod.rs               (nouveau)  Options, run(), orchestration, sortie
    release.rs           (nouveau)  JSON GitHub, semver, triplet, noms
    install.rs           (nouveau)  remplacement atomique Unix/Windows
  cli.rs                 (modifié)  sous-commande Upgrade + dispatch
  toolchain/setup.rs     (modifié)  utilise download.rs, comportement inchangé
```

API interne indicative :

```rust
// release.rs — pur, testable sans réseau
pub struct Release { pub tag: String, pub asset: Asset, pub checksums_url: String }
pub fn target_triple(os: &str, arch: &str, env: &str) -> Option<String>;
pub fn asset_name(tag: &str, triple: &str, os: &str) -> String;
pub fn parse_release(json: &str) -> Result<ReleaseTag, String>;      // latest | tag
pub fn pick_beta(json: &str) -> Result<ReleaseTag, String>;          // liste
pub fn checksum_for(checksums: &str, asset: &str) -> Result<String, String>;
pub fn is_newer(current: &str, candidate: &str) -> Result<bool, String>;

// install.rs — effets de bord, testable avec des chemins temporaires
pub enum InstallKind { User, Managed(&'static str), DevBuild, Unknown }
pub fn classify(exe: &Path, docker: bool) -> InstallKind;
pub fn replace(exe: &Path, new_binary: &Path) -> Result<(), String>;

// mod.rs
pub struct Options { check, dry_run, version, channel, yes, force }
pub fn upgrade(opts: &Options) -> i32;   // 0/1/2
```

Points d'attention :

- `download.rs` est extrait de `setup.rs` **sans changement de comportement** ;
  les tests existants de `setup.rs` suivent les fonctions déplacées.
- `upgrade` ne doit pas dépendre de `toolchain` (qui parle de R) : `download.rs`
  est au niveau de la crate.
- Aucune nouvelle dépendance hors `semver`. `serde`, `serde_json`, `sha2`,
  `clap` sont déjà là.
- Toute la résolution (JSON, triplet, checksums, semver, classification) est
  pure ; seuls `curl`, `tar`, `rename` et `remove_dir_all` touchent le disque.

## 7. Tests

### Unitaires (sans réseau, sans R)

- `target_triple` : matrice complète du tableau §4.3 + cibles inconnues
  (`riscv64`, `freebsd`, `windows` + `gnu`, etc. → `None`).
- `asset_name` : le tag garde son `v`, extension correcte par OS.
- `parse_release` / `pick_beta` : JSON minimal, tag sans `v`, prerelease,
  aucune prerelease, asset manquant, JSON invalide.
- `checksum_for` : ligne simple, `*nom`, nom absent, hash trop court, hash non
  hexadécimal, doublon.
- `is_newer` : `0.6.2 < 0.6.3`, `0.6.2 < 0.7.0`, `0.7.0 > 0.6.10`,
  `0.6.3-beta.1 < 0.6.3`, `0.6.3-beta.1 < 0.6.3-beta.2`.
- `classify` : table §5.3, cas `~/.local/bin`, `/usr/local/bin`, symlink.
- `confirm` : non-TTY sans `--yes` → refus (comportement déjà testé pour
  `setup-r`, à réutiliser).

### Intégration (Unix, `#[cfg(unix)]`)

- Serveur HTTP minimal dans le test (`std::net::TcpListener`, pas de crate) :
  sert un JSON de release, un `checksums.txt`, et une archive `.tar.gz`
  fabriquée avec `tar` contenant un faux `typr` (script shell qui répond à
  `--version`).
- Surcharges d'environnement pour les tests, sur le modèle de
  `TYPR_INSTALL_ORIGIN` :
  `TYPR_UPGRADE_API_BASE`, `TYPR_UPGRADE_DOWNLOAD_BASE`,
  `TYPR_UPGRADE_REPO` (défaut `we-data-ch/typr`).
- Scénarios : mise à jour réussie ; déjà à jour ; SHA-256 falsifié → binaire
  inchangé ; archive sans `typr` → refus ; dossier non inscriptible → message ;
  `--version` d'un tag inexistant → 404 propre ; `--check` → code 1 sans rien
  écrire ; `--dry-run` → aucun fichier temporaire.
- Le remplacement doit être testé en pointant une copie du binaire de test
  (`CARGO_BIN_EXE_typr`), pas le binaire réel du runner.

### Windows

- Le job `windows-latest` existe déjà dans `ci.yml` : ajouter les mêmes tests
  pour `classify`, le nommage des `.old-<pid>.exe`, et un remplacement réel
  d'un faux `.exe` (copie de `cmd.exe` ou binaire de test) pour valider le
  rename d'un exécutable « en cours d'exécution » si faisable, sinon tester la
  séquence sur un fichier non exécuté.

### Recette manuelle (avant release)

- Linux musl → dernière stable ; Linux gnu (`--gnu` installé) → gnu.
- macOS Intel et Apple Silicon ; Windows x86_64 et arm64.
- `--version` vers une version antérieure puis retour.
- `--channel beta` quand une prerelease existe, et quand il n'y en a pas.
- Installation Homebrew/Scoop/Cargo → refus + message.
- Lancement depuis un lien symbolique.
- Réseau coupé, proxy, rate-limit GitHub.

## 8. Documentation

- `crates/typr-cli/src/cli.rs` : doc de la sous-commande (une phrase + options).
- `README.md` §Install : ligne « Déjà installé ? `typr upgrade` ».
- `install/README.md` : section « Mettre à jour » avec `typr upgrade`,
  `--version`, `--channel beta`, et le rappel que les canaux gérés
  (Cargo/Homebrew/Scoop/Docker) se mettent à jour par leur gestionnaire.
- `RELEASING.md` : une note d'une ligne — `typr upgrade` lit le tag publié,
  le processus de release ne change pas.
- Site `typr.github.io` (dépôt séparé) : page d'installation à mettre à jour
  dans un second temps.

## 9. Sécurité et limites

- Le SHA-256 provient de la **même release** que l'archive : il protège contre
  une corruption, un miroir CDN altéré ou un téléchargement partiel, pas contre
  la compromission du compte GitHub. Une signature (`minisign`, `cosign`,
  attestation de build) serait l'étape suivante ; à mentionner explicitement
  dans la doc pour ne pas promettre plus que ce qui est fait.
- Aucun privilège administrateur : si le dossier n'est pas inscriptible,
  échouer avec un message, ne jamais tenter `sudo`.
- Aucune écriture hors du dossier du binaire (hors dossier temporaire frère,
  supprimé dans tous les cas).
- Aucune télémétrie, aucun appel réseau en dehors de la commande.
- `--force` sur un canal géré doit afficher un avertissement clair, pas un
  simple mot.

## 10. Découpage en étapes

| Étape | Contenu | Critère de fin |
|---|---|---|
| 0 | Enregistrer la/les décision(s) (§11) | `typr decision check` passe |
| 1 | Extraire `download.rs` de `setup.rs` | Tests existants verts, aucun changement de comportement |
| 2 | `upgrade` en lecture seule : `--check`, `--dry-run`, résolution, messages | Tests unitaires + intégration réseau locale |
| 3 | Installation Unix (SHA, unpack, sanity, rename atomique) | Recette Linux musl/gnu + macOS |
| 4 | Installation Windows (backup + rename, nettoyage) | Test CI Windows |
| 5 | Docs, aide CLI, note de release | `typr upgrade --help` cohérent, README à jour |

Estimation : 2 à 3 jours de travail, dont environ une demi-journée pour le
refactor `download.rs` et une demi-journée pour Windows.

### Amorçage

Les binaires ≤ 0.6.2 n'ont pas la commande : la première version qui
l'embarque devra être installée **une fois** avec `install.sh` (ou Cargo/brew),
puis `typr upgrade` prendra le relais. À dire dans la note de release.

## 11. Décisions à enregistrer

Aucune décision `accepted` n'entre en conflit : `0022` (le tag est le
déclencheur unique) et `0023` (les trois canaux de version) restent vrais —
`upgrade` ne lit que des tags publiés et ne touche pas à `Cargo.toml`. Le
principe du RFC rig (« `typr` n'installe jamais rien silencieusement ») est
respecté par une commande explicite + confirmation.

Décision proposée (créée en `proposed`, à passer en `accepted` après validation —
`typr decision add` n'a pas de `--status accepted` par défaut) :

```sh
typr decision add "typr upgrade remplace le binaire sauf s'il est géré ailleurs" \
  --tag release --doc crates/typr-cli/src/cli.rs --doc install/README.md
```

Contenu à y consigner : commande explicite uniquement, jamais de vérification
en arrière-plan ; `checksums.txt` de la release comme source de vérité ;
remplacement atomique du seul binaire invoqué ; refus par défaut des canaux
gérés (Cargo, Homebrew, Scoop, mise, asdf, Docker) et des builds `target/`,
avec `--force` explicite ; aucune élévation de privilèges.

## 12. Questions ouvertes

1. **Nom de l'option de version** : `--version` (cohérent avec `install.sh`,
   mais collision possible avec le flag clap racine) ou `--to <TAG>` ?
2. **Codes de sortie de `--check`** : 1 = mise à jour disponible (comme
   `setup-r --check` qui sort 1 quand une action est nécessaire) ou toujours 0
   avec un texte parsé ? Le plan propose 0/1/2.
3. **Confirmation par défaut** : demander comme `setup-r`, ou installer
   directement et réserver `--yes` à la CI ? Le plan demande par défaut.
4. **Prerelease** : `--channel beta` installe la dernière prerelease même si
   elle est plus ancienne que la stable (sémantique actuelle d'`install.sh`),
   ou seulement si elle est plus récente ? Le plan garde la sémantique
   d'`install.sh`.
5. **Nettoyage Windows** : supprimer les `*.old-*.exe` au début de chaque
   `upgrade`, ou ajouter un `typr upgrade --clean` séparé ? Le plan nettoie
   automatiquement, sans commande dédiée.
