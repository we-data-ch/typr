# Spécification fonctionnelle et technique
## Runner contextuel pour TypR — VSCode / Positron

### 1. Contexte et objectif

L'extension TypR pour VSCode et Positron doit proposer une fonctionnalité d'exécution du code TypR (`.ty`) qui s'adapte automatiquement au contexte dans lequel se trouve le fichier.

TypR propose deux environnements d'exécution fondamentalement différents :

1. **Exécution standalone** : exécution d'un fichier `.ty` indépendamment d'un projet TypR.
2. **Exécution dans un projet** : compilation des sources TypR du dossier `TypR/` vers les fichiers R correspondants du dossier `R/`, puis exécution du projet depuis sa racine.

L'objectif est de fournir une expérience utilisateur simple : l'utilisateur ouvre un fichier `.ty` et clique sur Run. L'extension détermine automatiquement le contexte et sélectionne la commande CLI appropriée.

L'extension ne doit pas réimplémenter la logique de compilation de TypR. Elle doit uniquement identifier le contexte et déléguer l'exécution à la CLI.

---

### 2. Sémantique des commandes CLI

L'extension doit respecter strictement la sémantique existante des commandes TypR.

#### 2.1. Exécution standalone

Une exécution standalone peut prendre deux formes.

**Mode temporaire :**

```bash
typr /chemin/vers/fichier.ty
```

Le fichier est exécuté sans conserver les fichiers R générés par cette exécution.

**Mode persistant :**

```bash
typr run /chemin/vers/fichier.ty
```

Le fichier est exécuté en conservant les fichiers R générés.

Ces deux commandes doivent rester distinctes dans l'extension, car elles répondent à deux besoins différents.

#### 2.2. Exécution d'un projet

Dans un projet TypR, les sources sont organisées selon la structure suivante :

```text
mon-projet/
├── DESCRIPTION
├── NAMESPACE
├── TypR/
│   ├── main.ty
│   ├── utils.ty
│   └── modules/
│       └── example.ty
└── R/
```

La compilation du projet transforme les sources :

```text
TypR/main.ty           → R/main.R
TypR/utils.ty          → R/utils.R
TypR/modules/example.ty → R/modules/example.R
```

L'exécution doit être déclenchée depuis la racine du projet :

```bash
cd mon-projet
typr run
```

**Important :** il ne faut pas utiliser `typr run fichier.ty` dans ce contexte. Cette commande correspond à une exécution standalone et ne déclenche pas le processus de compilation du projet.

La commande `typr run` doit être exécutée sans argument de fichier, avec la racine du projet comme répertoire de travail.

---

### 3. Détection automatique du contexte

L'extension doit être capable de déterminer si le fichier actuellement ouvert appartient à un projet TypR.

La détection doit partir du chemin absolu du fichier actif et remonter progressivement dans l'arborescence pour identifier la racine éventuelle du projet.

#### 3.1. Identification d'un projet

La détection doit s'appuyer sur les marqueurs de projet reconnus par TypR.

Pour la structure actuelle des projets R, les marqueurs sont :

- `DESCRIPTION`
- `NAMESPACE`
- Le répertoire source `TypR/`

La détection doit être cohérente avec celle utilisée par la CLI et le serveur LSP.

Il ne faut pas considérer qu'un simple dossier ouvert dans VSCode constitue automatiquement un projet TypR.

#### 3.2. Identification d'un fichier appartenant au projet

Un fichier est considéré comme appartenant au projet lorsqu'il se trouve dans le répertoire source `TypR/` d'un projet reconnu.

Exemple :

```text
workspace/
└── mon-projet/
    ├── DESCRIPTION
    ├── NAMESPACE
    ├── TypR/
    │   └── analysis.ty
    └── R/
```

Pour `analysis.ty`, l'extension doit identifier :

```text
Execution context: Project
Project root: workspace/mon-projet
Source directory: workspace/mon-projet/TypR
Output directory: workspace/mon-projet/R
```

Si aucun projet n'est détecté, le fichier est considéré comme standalone.

#### 3.3. Gestion des workspaces multiples

VSCode permet d'ouvrir plusieurs dossiers dans un même workspace.

La détection ne doit donc pas se limiter au premier dossier ouvert.

Elle doit partir du fichier actif et rechercher le projet auquel celui-ci appartient.

Chaque projet doit pouvoir être exécuté indépendamment des autres dossiers ouverts.

---

### 4. Comportement du bouton Run

L'extension doit proposer une commande principale :

```text
TypR: Run
```

Cette commande est contextuelle.

Elle doit utiliser le résultat de la détection du contexte d'exécution.

#### Cas A : fichier standalone

Exemple :

```text
workspace/
└── analysis.ty
```

Lorsque l'utilisateur clique sur Run :

1. Sauvegarder le fichier actif.
2. Vérifier qu'il s'agit bien d'un fichier `.ty`.
3. Détecter l'absence de projet TypR.
4. Déterminer le mode standalone configuré.
5. Exécuter la commande appropriée.

Par défaut :

```bash
typr /chemin/vers/analysis.ty
```

Si l'utilisateur a choisi le mode persistant :

```bash
typr run /chemin/vers/analysis.ty
```

#### Cas B : fichier appartenant à un projet

Exemple :

```text
mon-projet/
├── DESCRIPTION
├── NAMESPACE
├── TypR/
│   ├── main.ty
│   └── analysis.ty
└── R/
```

Lorsque l'utilisateur clique sur Run depuis `analysis.ty` :

1. Sauvegarder le fichier actif.
2. Détecter la racine du projet.
3. Vérifier que le fichier appartient au répertoire source `TypR/`.
4. Définir le répertoire de travail sur la racine du projet.
5. Exécuter :

```bash
typr run
```

L'extension ne doit transmettre aucun chemin de fichier à la CLI.

La CLI est responsable de la compilation des sources TypR vers `R/` et de l'exécution du projet.

**Attention :** dans ce contexte, le bouton Run ne signifie pas nécessairement exécuter individuellement le fichier ouvert. Il signifie exécuter le projet auquel ce fichier appartient.

---

### 5. Configuration du mode standalone

L'utilisateur doit pouvoir choisir s'il souhaite conserver les fichiers R générés lors d'une exécution standalone.

Ajouter le paramètre suivant dans les préférences de l'extension :

```json
{
    "typr.run.standaloneMode": "temporary"
}
```

Valeurs possibles :

| Valeur | Comportement | Commande |
|---|---|---|
| `temporary` | Ne pas conserver les fichiers R générés | `typr fichier.ty` |
| `persistent` | Conserver les fichiers R générés | `typr run fichier.ty` |

Valeur par défaut : `temporary`.

Ce paramètre ne doit avoir aucun effet sur l'exécution dans un projet.

Dans un projet, la commande doit toujours être :

```bash
typr run
```

---

### 6. Interface utilisateur

L'extension doit proposer les commandes suivantes dans la palette de commandes.

| Commande | Description |
|---|---|
| `TypR: Run` | Exécution contextuelle du fichier ou du projet |
| `TypR: Run Project` | Exécution explicite du projet |
| `TypR: Restart Language Server` | Redémarrage du serveur LSP |

La commande `TypR: Run Project` doit être disponible uniquement lorsqu'un projet TypR peut être identifié.

La commande principale `TypR: Run` doit également être accessible depuis la barre d'actions de l'éditeur lorsqu'un fichier `.ty` est actif.

Le raccourci clavier existant pour l'exécution du projet doit être conservé si possible.

L'interface doit également permettre à l'utilisateur de comprendre dans quel contexte l'exécution sera effectuée.

Exemples d'informations :

```text
TypR: Standalone execution
```

ou :

```text
TypR: Project execution — mon-projet
```

---

### 7. Gestion de l'exécution

L'exécution doit utiliser un terminal intégré de VSCode/Positron.

Le terminal doit :

- Afficher les sorties standard et les erreurs.
- Permettre de consulter les messages de la CLI.
- Conserver les sorties après la fin de l'exécution.
- Afficher le code de sortie en cas d'échec.
- Être réutilisable entre plusieurs exécutions.

Le nom du terminal peut être :

```text
TypR Runner
```

L'extension doit gérer correctement les espaces et les caractères spéciaux dans les chemins de fichiers.

Il est préférable d'utiliser les API de terminal de VSCode plutôt que de construire une commande shell à partir de chaînes non échappées.

#### Sauvegarde préalable

Avant toute exécution, le document actif doit être sauvegardé.

Si la sauvegarde échoue ou si le document ne peut pas être enregistré, l'exécution doit être interrompue.

Un document non enregistré (`untitled`) ne doit pas être exécuté silencieusement.

---

### 8. Architecture technique recommandée

La logique de sélection de la commande doit être centralisée dans un service dédié.

Exemple de structure :

```text
src/
├── commands/
│   ├── run.ts
│   └── runProject.ts
├── execution/
│   ├── context.ts
│   ├── projectDetection.ts
│   ├── executionResolver.ts
│   └── runner.ts
└── extension.ts
```

#### 8.1. Modèle de contexte

Utiliser un type discriminé pour éviter les ambiguïtés.

```typescript
type ExecutionContext =
    | {
        kind: "standalone";
        filePath: string;
        workingDirectory: string;
        mode: "temporary" | "persistent";
    }
    | {
        kind: "project";
        filePath: string;
        projectRoot: string;
        sourceDirectory: string;
        outputDirectory: string;
    };
```

#### 8.2. Résolution du contexte

Une fonction centralisée doit identifier le contexte :

```typescript
async function resolveExecutionContext(
    filePath: string
): Promise<ExecutionContext>
```

Cette fonction est responsable de :

- Vérifier que le fichier existe.
- Identifier son emplacement.
- Rechercher un projet TypR parent.
- Vérifier que le fichier appartient à son répertoire source.
- Retourner le contexte approprié.

Elle ne doit pas lancer de processus.

#### 8.3. Résolution de la commande

Une seconde fonction transforme le contexte en commande CLI :

```typescript
function resolveExecutionCommand(
    context: ExecutionContext
): {
    command: string;
    args: string[];
    cwd: string;
}
```

Résultat attendu :

**Standalone temporaire :**

```typescript
{
    command: "typr",
    args: ["/absolute/path/analysis.ty"],
    cwd: "/absolute/path"
}
```

**Standalone persistant :**

```typescript
{
    command: "typr",
    args: ["run", "/absolute/path/analysis.ty"],
    cwd: "/absolute/path"
}
```

**Projet :**

```typescript
{
    command: "typr",
    args: ["run"],
    cwd: "/absolute/path/mon-projet"
}
```

Le chemin du binaire doit provenir du paramètre existant `typr.path`.

#### 8.4. Exécution

Le runner doit être indépendant de la détection et de la résolution de commande.

Il reçoit une commande déjà résolue, ouvre ou réutilise le terminal TypR et déclenche l'exécution.

Cette séparation facilitera les évolutions futures et permettra de réutiliser le même mécanisme dans d'autres éditeurs.

---

### 9. Gestion des erreurs

L'extension doit gérer au minimum les situations suivantes :

| Situation | Comportement attendu |
|---|---|
| Aucun fichier actif | Désactiver la commande Run |
| Fichier qui n'est pas `.ty` | Désactiver la commande Run |
| Fichier non enregistré | Demander ou effectuer sa sauvegarde |
| Projet non détecté | Utiliser le mode standalone |
| Projet détecté mais fichier hors de `TypR/` | Ne pas déclencher automatiquement l'exécution du projet |
| Binaire TypR introuvable | Afficher une erreur explicite |
| Échec de la compilation | Afficher les erreurs retournées par TypR |
| Échec de l'exécution R | Afficher les erreurs retournées par R |
| Plusieurs projets ouverts | Utiliser celui auquel appartient le fichier actif |

L'extension ne doit jamais basculer silencieusement d'une exécution projet vers une exécution standalone lorsqu'une erreur survient pendant la compilation du projet.

---

### 10. Tests d'acceptation

Les tests suivants doivent valider le comportement du runner.

**Test 1 — Standalone temporaire**

Structure :

```text
workspace/
└── test.ty
```

Résultat attendu :

```bash
typr /absolute/path/test.ty
```

Aucun fichier R généré ne doit être conservé conformément au comportement de la CLI.

**Test 2 — Standalone persistant**

Structure identique.

Configuration :

```json
{
    "typr.run.standaloneMode": "persistent"
}
```

Résultat attendu :

```bash
typr run /absolute/path/test.ty
```

Les fichiers R générés doivent être conservés.

**Test 3 — Projet TypR**

Structure :

```text
project/
├── DESCRIPTION
├── NAMESPACE
├── TypR/
│   ├── main.ty
│   └── utils.ty
└── R/
```

Ouvrir `utils.ty` et cliquer sur Run.

Résultat attendu :

```bash
cd /absolute/path/project
typr run
```

Les sources du projet sont compilées dans `R/` selon la structure de `TypR/`.

**Test 4 — Projet dans un sous-dossier**

Structure :

```text
workspace/
└── project/
    ├── DESCRIPTION
    ├── NAMESPACE
    ├── TypR/
    │   └── main.ty
    └── R/
```

Résultat attendu : le répertoire de travail est `project/`, et non `workspace/`.

**Test 5 — Plusieurs projets**

Structure :

```text
workspace/
├── project-a/
│   ├── DESCRIPTION
│   ├── NAMESPACE
│   └── TypR/
│       └── main.ty
└── project-b/
    ├── DESCRIPTION
    ├── NAMESPACE
    └── TypR/
        └── main.ty
```

L'exécution doit utiliser le projet auquel appartient le fichier actif.

**Test 6 — Chemins avec espaces**

Structure :

```text
Mes projets/
└── Mon projet TypR/
    ├── DESCRIPTION
    ├── NAMESPACE
    └── TypR/
        └── main.ty
```

Le runner doit fonctionner correctement sous Linux, macOS et Windows.

---

### 11. Critères de validation

La fonctionnalité est considérée comme terminée lorsque :

- Le bouton Run fonctionne aussi bien en standalone que dans un projet.
- La détection du contexte est automatique.
- Les deux modes standalone sont configurables.
- L'exécution d'un projet utilise exclusivement `typr run` depuis sa racine.
- Les fichiers générés dans un projet sont placés dans `R/` conformément au comportement de la CLI.
- Aucun mécanisme de compilation parallèle n'est développé dans l'extension.
- Le runner fonctionne sous VSCode et Positron.
- Les erreurs de compilation et d'exécution sont correctement affichées.
- Le fonctionnement est compatible avec les chemins contenant des espaces et les workspaces multiples.

### 12. Principe architectural fondamental

Le runner doit être considéré comme une couche d'intégration entre l'éditeur et la CLI TypR.

Il ne doit pas chercher à déterminer lui-même comment compiler un projet ou comment organiser les fichiers générés.

Sa responsabilité se limite à trois opérations :

1. Identifier le contexte d'exécution.
2. Résoudre la commande TypR appropriée.
3. Exécuter cette commande depuis le bon répertoire de travail.

La CLI demeure l'unique responsable de la compilation et de l'exécution du code TypR.
