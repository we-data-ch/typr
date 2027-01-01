#!/usr/bin/env pwsh
# Tests de install/install.ps1, sans reseau.
#
# Le script ne parle qu'a une release : redirection de `/releases/latest`, flux
# Atom, archives .zip et `checksums.txt`. Le serveur de fixtures (voir
# fixture-server.py) reproduit ces quatre points, ce qui permet de tester le
# chemin heureux *et* les refus - notamment le SHA falsifie, qu'on ne peut pas
# produire sur une vraie release sans la compromettre.
#
#   pwsh install/tests/run-tests.ps1
#
# Le meme script est execute par le job `install` de ci.yml.

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$Here       = Split-Path -Parent $MyInvocation.MyCommand.Path
$AnalyzerSettings = Join-Path $PSScriptRoot 'PSScriptAnalyzerSettings.psd1'
$InstallPs1 = Join-Path (Split-Path -Parent $Here) 'install.ps1'
$RepoPath   = 'we-data-ch/typr'
$StableTag  = 'v9.9.9'
$BetaTag    = 'v9.9.9-beta.1'

$script:Passed = 0
$script:Failed = 0
$script:Root   = $null
$script:Server = $null

# ---------------------------------------------------------------------------

function Ok {
    param([string] $Message)
    $script:Passed++
    Write-Host "  $([char]0x2713) $Message" -ForegroundColor Green
}

function Ko {
    param([string] $Message, [string] $Detail)
    $script:Failed++
    Write-Host "  $([char]0x2717) $Message" -ForegroundColor Red
    if ($Detail) { Write-Host "      $Detail" -ForegroundColor Red }
}

function Check-Rc {
    param([int] $Expected, [int] $Actual, [string] $Message)
    if ($Expected -eq $Actual) { Ok $Message }
    else { Ko $Message "code de retour $Actual, attendu $Expected" }
}

function Check-Contains {
    param([string] $Output, [string] $Needle, [string] $Message)
    if ($Output -and $Output.Contains($Needle)) { Ok $Message }
    else { Ko $Message "'$Needle' absent de la sortie : $Output" }
}

function Check-NotContains {
    param([string] $Output, [string] $Needle, [string] $Message)
    if ($Output -and $Output.Contains($Needle)) {
        Ko $Message "'$Needle' present alors qu'il ne devait pas l'etre"
    }
    else { Ok $Message }
}

function Check-Path {
    param([string] $Path, [bool] $ShouldExist, [string] $Message)
    if ([bool](Test-Path -LiteralPath $Path) -eq $ShouldExist) { Ok $Message }
    else { Ko $Message "$Path : existence inattendue" }
}

# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

# Un " binaire " de trois lignes : le script l'extrait, le copie et l'execute
# avec `--version`. Assez pour couvrir le chemin complet sans telecharger 11 Mo
# ni dependre d'une release existante.
function Get-Targets {
    # Une archive par cible conceivable : le script resout sa cible a partir de
    # l'architecture de la machine, que les fixtures ne peuvent pas faire varier.
    return @(
        'x86_64-pc-windows-msvc', 'aarch64-pc-windows-msvc',
        'x86_64-unknown-linux-musl', 'x86_64-apple-darwin'
    )
}

function New-StubArchive {
    param([string] $Dir, [string] $Tag, [string] $Target)

    $name = "typr-$Tag-$Target.zip"
    $stage = Join-Path $Dir 'stage'
    if (Test-Path $stage) { Remove-Item $stage -Recurse -Force }
    New-Item -ItemType Directory -Path $stage -Force | Out-Null

    # Un script bat nomme typr.exe : c'est le seul format que PowerShell peut
    # executer sous Linux, ou la suite tourne. Le script teste s'en fiche - il
    # copie et invoque le fichier sans regarder ce qu'il contient.
    Set-Content -LiteralPath (Join-Path $stage 'typr.exe') -Encoding Ascii -Value @(
        '@echo off',
        'if not "%1"=="--version" exit /b 2',
        'echo typr-cli 0.0.0-fixture'
    )

    # On zippe a la main : Compress-Archive n'est pas disponible sous Linux, et
    # System.IO.CompressionZipFile l'est partout.
    Add-Type -AssemblyName System.IO.Compression.FileSystem
    $zipPath = Join-Path $Dir $name
    if (Test-Path $zipPath) { Remove-Item $zipPath -Force }
    [System.IO.Compression.ZipFile]::CreateFromDirectory($stage, $zipPath)

    $sha = (Get-FileHash -LiteralPath $zipPath -Algorithm SHA256).Hash.ToLowerInvariant()
    Add-Content -LiteralPath (Join-Path $Dir 'checksums.txt') -Value "$sha  $name"
    Remove-Item $stage -Recurse -Force
}

function Set-FakeChecksum {
    param([string] $Target)
    $dir = Join-Path $script:Root "$RepoPath/releases/download/$StableTag"
    $sums = Join-Path $dir 'checksums.txt'
    $out = @()
    foreach ($line in (Get-Content -LiteralPath $sums)) {
        if ($line -match "\s+typr-$StableTag-$([regex]::Escape($Target))\.zip$") {
            $out += "0000000000000000000000000000000000000000000000000000000000000000  $($line -split '\s+' | Select-Object -Last 1)"
        }
        else {
            $out += $line
        }
    }
    Set-Content -LiteralPath $sums -Value $out
}

function Reset-Checksums {
    param([string] $Tag, [string] $Target)
    $dir = Join-Path $script:Root "$RepoPath/releases/download/$Tag"
    Remove-Item (Join-Path $dir 'checksums.txt') -Force -ErrorAction SilentlyContinue
    New-StubArchive $dir $Tag $Target
}

function New-FixtureTree {
    $script:Root = Join-Path ([System.IO.Path]::GetTempPath()) ("typr-ps-tests-" + [Guid]::NewGuid().ToString('N'))
    $rel = Join-Path $script:Root "$RepoPath/releases"
    New-Item -ItemType Directory -Path $rel -Force | Out-Null
    Set-Content -LiteralPath (Join-Path $rel 'LATEST') -Value $StableTag

    foreach ($t in (Get-Targets)) {
        New-StubArchive (Join-Path $rel "download/$StableTag") $StableTag $t
        New-StubArchive (Join-Path $rel "download/$BetaTag") $BetaTag $t
    }

    Set-Content -LiteralPath (Join-Path $script:Root "$RepoPath/releases.atom") -Encoding Ascii -Value @(
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<feed xmlns="http://www.w3.org/2005/Atom">',
        '  <title>Release notes from typr</title>',
        "  <id>tag:github.com,2008:https://github.com/$RepoPath/releases</id>",
        "  <entry><id>tag:github.com,2008:Repository/1/$StableTag</id></entry>",
        "  <entry><id>tag:github.com,2008:Repository/1/$BetaTag</id></entry>",
        '  <entry><id>tag:github.com,2008:Repository/1/v0.1.0</id></entry>',
        '</feed>'
    )
}

function Start-FixtureServer {
    param([string] $Python)

    $psi = [System.Diagnostics.ProcessStartInfo]::new()
    $psi.FileName = $Python
    $psi.ArgumentList.Add((Join-Path $Here 'fixture-server.py'))
    $psi.ArgumentList.Add($script:Root)
    $psi.RedirectStandardOutput = $true
    $psi.UseShellExecute = $false
    return [System.Diagnostics.Process]::Start($psi)
}

# ---------------------------------------------------------------------------
# Lancement de l'installeur
#
# `pwsh -File` dans un processus separe, et non `& $InstallPs1` : le script
# appelle `exit`, qui dans un appel in-process ne ferait que terminer le script
# appele - le code de retour se perdrait, et " refus d'un SHA falsifie " et
# " refus d'un tag illisible " rendraient tous deux 0.
function Invoke-Install {
    param([string] $InstallDir, [string] $ExtraEnv = '', [string[]] $Options = @('-DryRun'))

    $envArgs = @(
        "`$env:TYPR_INSTALL_DIR='$InstallDir'",
        "`$env:TYPR_INSTALL_TARGET='x86_64-pc-windows-msvc'",
        "`$env:TYPR_INSTALL_ORIGIN='$($script:Origin)'"
    )
    if ($ExtraEnv) { $envArgs += $ExtraEnv }

    # `exit $LASTEXITCODE` explicite : `& script.ps1` ne propage pas le code de
    # sortie du script appele vers le processus - sans cette ligne, un refus
    # 2 (usage) serait indiscernable d'un refus 1 (environnement).
    $command = ($envArgs -join '; ') + "; & '$InstallPs1' " + ($Options -join ' ') + " 2>&1; exit `$LASTEXITCODE"

    $out = & pwsh -NoProfile -Command $command 2>&1 | Out-String
    return @($out, $LASTEXITCODE)
}

# Le chemin reel de l'utilisateur est `irm ... | iex`, ou le script arrive comme
# texte et non comme fichier. Ce n'est pas la meme execution que -File : on
# verifie que le texte survit a ce mode - notamment que son bloc `param` est
# accepte par `iex` et que l'echec s'y propere toujours.
#
# `iex` ne prend pas d'argument : les options ne sont pas transmissibles par
# cette voie, ce qui est aussi ce que verra l'utilisateur. Les variables
# d'environnement, elles, le sont.
function Invoke-InstallViaIex {
    param([string] $InstallDir, [string] $Origin)

    if (-not $Origin) { $Origin = $script:Origin }

    $command = @(
        "`$env:TYPR_INSTALL_DIR='$InstallDir'",
        "`$env:TYPR_INSTALL_TARGET='x86_64-pc-windows-msvc'",
        "`$env:TYPR_INSTALL_ORIGIN='$Origin'",
        "`$src = Get-Content -Raw -LiteralPath '$InstallPs1'",
        'iex $src 2>&1'
    ) -join '; '

    $out = & pwsh -NoProfile -Command $command 2>&1 | Out-String
    return @($out, $LASTEXITCODE)
}

function Work {
    param([string] $Name)
    $dir = Join-Path $script:Root "work-$Name"
    New-Item -ItemType Directory -Path $dir -Force | Out-Null
    return $dir
}

# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------

function Test-Syntax {
    Write-Host 'Analyse statique'
    $errors = $null
    [System.Management.Automation.Language.Parser]::ParseFile(
        $InstallPs1, [ref]$null, [ref]$errors) | Out-Null
    if ($errors -and $errors.Count -gt 0) {
        Ko 'install.ps1 - analyse syntaxique' ($errors | ForEach-Object { $_.Message } | Out-String)
    }
    else {
        Ok 'install.ps1 - analyse syntaxique'
    }

    # Le BOM n'est pas une coquetterie : PowerShell 5.1 lit un .ps1 sans BOM
    # comme de l'ANSI, avec la page de code de la machine. Sur un Windows
    # francais ou allemand - les deux cibles principales du projet - chaque
    # Pas de BOM : `irm ... | iex` envoie le contenu comme chaine, et un BOM
    # U+FEFF en tete fait echouer le parsing de [CmdletBinding()]/param().
    # Les caracteres non-ASCII sont evites dans le script pour rester
    # compatibles avec PS 5.1 lisant les fichiers sans BOM en ANSI.
    $head = [System.IO.File]::ReadAllBytes($InstallPs1)[0..2]
    if ($head[0] -eq 0xEF -and $head[1] -eq 0xBB -and $head[2] -eq 0xBF) {
        Ko 'install.ps1 - pas de BOM UTF-8 (compat irm|iex)' (
            "BOM UTF-8 detecte ; cela casse 'irm ... | iex' sur PS 5.1. " +
            "Octets : $($head -join ' ')")
    }
    else {
        Ok 'install.ps1 - pas de BOM UTF-8 (compat irm|iex)'
    }

    if (-not (Get-Module -ListAvailable PSScriptAnalyzer)) {
        Ko 'PSScriptAnalyzer est disponible' 'module absent de l image de test'
        return
    }
# `-Settings` avec un dictionnaire est accepte par l'API mais
    # silencieusement ignore dans PSScriptAnalyzer 1.25 : le nombre de
    # constatations ne change pas, que la liste soit vide ou complete.
    # `-ExcludeRule` est le mecanisme verifie - un fichier jetable contenant
    # `Write-Host` passe de 1 constatation a 0 avec, et reste a 1 sans.
    #
    # La liste vient du fichier de configuration, pour que les raisons soient
    # ecrites a un seul endroit.
    $excluded = (Import-PowerShellDataFile -Path $AnalyzerSettings).Excluded
    $findings = Invoke-ScriptAnalyzer -Path $InstallPs1 -ExcludeRule $excluded
    if ($findings) {
        Ko 'install.ps1 - PSScriptAnalyzer' (
            ($findings | ForEach-Object {
                "ligne $($_.Line) [$($_.RuleName)] $($_.Message)"
            }) -join "`n")
    }
    else {
        Ok 'install.ps1 - PSScriptAnalyzer'
    }
}

function Test-Iex {
    Write-Host 'Mode irm | iex'
    # `irm ... | iex` est la forme documentee pour Windows : le texte arrive dans
    # la portee de l'appelant, pas comme fichier. Deux differences reelles avec
    # `pwsh -File` sont verifiees ici :
    #
    #   - `iex` ne transmet aucun argument. Les options (-DryRun, -Version...) sont
    #     inaccessibles par cette voie ; seules les variables d'environnement
    #     passent. Le test ne peut donc pas etre " juste une simulation ".
    #   - un `exit` y termine le processus appelant. C'est voulu pour un
    #     echec, mais cela signifie que la session interactive est perdue si le
    #     script echoue. D'ou un test d'echec : il doit bien rendre 1, et non
    #     laisser croire a un succes.
    $dir = Work 'iex'
    $r = Invoke-InstallViaIex $dir
    Check-Rc 0 $r[1] 'iex installe et sort en 0'
    Check-Contains $r[0] 'installe dans' 'iex installe reellement'
    Check-Path (Join-Path $dir 'typr.exe') $true 'iex pose le binaire'

    $badDir = Work 'iex-bad'
    $r = Invoke-InstallViaIex $badDir "$($script:Origin)/inexistant"
    Check-Rc 1 $r[1] 'iex propage un echec en 1'
    Check-Path (Join-Path $badDir 'typr.exe') $false 'iex en echec n installe rien'
}

function Test-DryRun {
    Write-Host ' -DryRun'
    $dir = Work 'dryrun'
    $r = Invoke-Install $dir
    Check-Rc 0 $r[1] '-DryRun sort en 0'
    Check-Contains $r[0] 'Simulation' '-DryRun annonce la simulation'
    Check-Contains $r[0] 'windows-msvc' '-DryRun resout une cible Windows'
    Check-Contains $r[0] $StableTag '-DryRun resout la derniere version stable'
    Check-NotContains $r[0] 'Extraction' '-DryRun n''extrait rien'
    $leftover = Get-ChildItem -LiteralPath $dir -ErrorAction SilentlyContinue
    if (-not $leftover) { Ok '-DryRun n''ecrit rien' } else { Ko '-DryRun n''ecrit rien' ($leftover.Name) }
}

function Test-HappyPath {
    Write-Host 'Installation reelle'
    $dir = Work 'default'
    $r = Invoke-Install $dir @() @()
    Check-Rc 0 $r[1] 'installation par defaut'
    Check-Contains $r[0] 'SHA-256 correct' 'le SHA-256 est verifie'
    Check-Contains $r[0] $StableTag 'la version installee est annoncee'
    if (Test-Path (Join-Path $dir 'typr.exe')) { Ok 'le binaire est installe' }
    else { Ko 'le binaire est installe' $r[0] }

    # Idempotence : relancer ne doit ni echouer ni laisser de doublon.
    $r = Invoke-Install $dir @() @()
    Check-Rc 0 $r[1] 'seconde installation (idempotence)'
    if (Test-Path (Join-Path $dir 'typr.exe')) { Ok 'le binaire survit a la reinstallation' }
    else { Ko 'le binaire survit a la reinstallation' }
}

function Test-PinnedVersion {
    Write-Host 'Version epinglee'
    $r = Invoke-Install (Work 'pinned') @() @('-DryRun', '-Version', $StableTag)
    Check-Rc 0 $r[1] '-Version sort en 0'
    Check-Contains $r[0] $StableTag '-Version est respecte'

    # Sans le " v " initial, comme dans le README.
    $r = Invoke-Install (Work 'pinned2') @() @('-DryRun', '-Version', $StableTag.TrimStart('v'))
    Check-Contains $r[0] $StableTag '-Version sans le v initial est normalise'

    $r = Invoke-Install (Work 'pinned3') @() @('-DryRun', '-Version', 'pas-un-tag')
    Check-Rc 2 $r[1] 'un tag illisible sort en 2'
    Check-Contains $r[0] 'tag illisible' 'le tag illisible est nomme'
}

function Test-BetaChannel {
    Write-Host 'Canal beta'
    $r = Invoke-Install (Work 'beta') @() @('-DryRun', '-Channel', 'beta')
    Check-Rc 0 $r[1] '-Channel beta resout une prerelease'
    Check-Contains $r[0] $BetaTag '-Channel beta choisit la prerelease, pas la stable'

    $r = Invoke-Install (Work 'beta2') @() @('-Channel', 'beta')
    Check-Rc 0 $r[1] 'installation depuis le canal beta'
    if (Test-Path (Join-Path $script:Root 'work-beta2/typr.exe')) { Ok 'le binaire beta est installe' }
    else { Ko 'le binaire beta est installe' $r[0] }
}

function Test-BadChecksum {
    Write-Host 'SHA-256 falsifie'
    Set-FakeChecksum 'x86_64-pc-windows-msvc'
    $dir = Work 'badsha'
    $r = Invoke-Install $dir @() @()
    Check-Rc 1 $r[1] 'le script refuse un SHA falsifie'
    Check-Contains $r[0] 'SHA-256 falsifie' 'le message nomme la cause'
    Check-Contains $r[0] "rien n'est installe" 'le message dit que rien n''est installe'
    if (-not (Test-Path (Join-Path $dir 'typr.exe'))) { Ok 'aucun binaire n''est laisse sur le disque' }
    else { Ko 'aucun binaire n''est laisse sur le disque' }

    Reset-Checksums $StableTag 'x86_64-pc-windows-msvc'
}

function Test-BadChecksumBypass {
    Write-Host "TYPR_INSTALL_VERIFY=0"
    Set-FakeChecksum 'x86_64-pc-windows-msvc'
    $dir = Work 'nosha'
    $r = Invoke-Install $dir "`$env:TYPR_INSTALL_VERIFY='0'" @()
    Check-Rc 0 $r[1] "TYPR_INSTALL_VERIFY=0 installe sans verifier"
    Check-Contains $r[0] 'desactivee' "TYPR_INSTALL_VERIFY=0 est annonce"
    Reset-Checksums $StableTag 'x86_64-pc-windows-msvc'
}

function Test-MissingChecksums {
    Write-Host 'checksums.txt absent ou malforme'
    $dir = Join-Path $script:Root "$RepoPath/releases/download/$StableTag"

    # Absent
    $saved = Get-Content -LiteralPath (Join-Path $dir 'checksums.txt')
    Remove-Item (Join-Path $dir 'checksums.txt') -Force
    $inst = Work 'nosum'
    $r = Invoke-Install $inst @() @()
    Check-Rc 1 $r[1] 'checksums.txt absent -> echec'
    Check-Contains $r[0] 'checksums.txt introuvable' "l'absence est nommee explicitement"
    if (-not (Test-Path (Join-Path $inst 'typr.exe'))) { Ok "rien n'est installe sans checksums.txt" }
    else { Ko "rien n'est installe sans checksums.txt" }
    Set-Content -LiteralPath (Join-Path $dir 'checksums.txt') -Value $saved

    # Present mais sans la ligne de cet artefact : c'est le cas de
    # `sha256sum -c`, qui tente de verifier les sept autres archives.
    $out = @($saved | Where-Object { $_ -notmatch 'windows-msvc\.zip$' })
    $out += "1111111111111111111111111111111111111111111111111111111111111111  typr-$StableTag-x86_64-pc-windows-msvc.zip.exe"
    Set-Content -LiteralPath (Join-Path $dir 'checksums.txt') -Value $out
    $inst = Work 'nosum2'
    $r = Invoke-Install $inst @() @()
    Check-Rc 1 $r[1] 'checksums.txt sans la ligne attendue -> echec'
    Check-Contains $r[0] 'ne contient aucune ligne pour' 'la ligne manquante est nommee'
    if (-not (Test-Path (Join-Path $inst 'typr.exe'))) { Ok "rien n'est installe sans ligne correspondante" }
    else { Ko "rien n'est installe sans ligne correspondante" }

    # Malforme : la ligne existe, le SHA est illisible.
    Set-Content -LiteralPath (Join-Path $dir 'checksums.txt') `
        -Value "pas-un-sha  typr-$StableTag-x86_64-pc-windows-msvc.zip"
    $inst = Work 'badline'
    $r = Invoke-Install $inst @() @()
    Check-Rc 1 $r[1] 'checksums.txt malforme -> echec'
    Check-Contains $r[0] 'malform' 'la malformation est nommee'
    if (-not (Test-Path (Join-Path $inst 'typr.exe'))) { Ok "rien n'est installe sur une ligne malformee" }
    else { Ko "rien n'est installe sur une ligne malformee" }

    Reset-Checksums $StableTag 'x86_64-pc-windows-msvc'
}

function Test-MissingRelease {
    Write-Host 'Release absente'
    $r = Invoke-Install (Work 'ghost') @() @('-Version', 'v0.0.1-does-not-exist')
    Check-Rc 1 $r[1] 'un tag inexistant echoue'
    Check-Contains $r[0] 'telechargement echoue' "l'echec de telechargement est explicite"
}

function Test-ContainedWrites {
    Write-Host 'Ecritures contenues'
    $dir = Work 'contained'
    $r = Invoke-Install $dir @() @()
    Check-Rc 0 $r[1] 'installation avec un dossier explicite'
    $stray = Get-ChildItem -LiteralPath $dir | Where-Object { $_.Name -ne 'typr.exe' }
    if (-not $stray) { Ok "le dossier d'installation ne contient que le binaire" }
    else { Ko "le dossier d'installation ne contient que le binaire" ($stray.Name -join ', ') }

    $leftovers = Get-ChildItem -LiteralPath ([System.IO.Path]::GetTempPath()) -Filter 'typr-install-*' -ErrorAction SilentlyContinue
    if (-not $leftovers) { Ok 'aucun dossier temporaire laisse derriere' }
    else { Ko 'aucun dossier temporaire laisse derriere' ($leftovers.Name -join ', ') }
}

# ---------------------------------------------------------------------------

function Main {
    Write-Host 'install.ps1 - tests'
    Write-Host ''

    $python = (Get-Command python3 -ErrorAction SilentlyContinue)
    if (-not $python) { Write-Error 'python3 est requis pour le serveur de fixtures.'; exit 1 }

Test-Syntax

    # Le port est choisi par le serveur ; on le recupere en lisant sa sortie.
    New-FixtureTree
    $script:Server = Start-FixtureServer $python.Source

    $portLine = $script:Server.StandardOutput.ReadLine()
    if ($portLine -notmatch 'PORT (\d+)') { Write-Error "le serveur n'a pas demarre : $portLine"; exit 1 }
    $script:Origin = "http://127.0.0.1:$($Matches[1])"

    try {
        Test-Iex
        Test-DryRun
        Test-HappyPath
        Test-PinnedVersion
        Test-BetaChannel
        Test-BadChecksum
        Test-BadChecksumBypass
        Test-MissingChecksums
        Test-MissingRelease
        Test-ContainedWrites
    }
    finally {
        if ($script:Server -and -not $script:Server.HasExited) { $script:Server.Kill() }
        Remove-Item -LiteralPath $script:Root -Recurse -Force -ErrorAction SilentlyContinue
    }

    Write-Host ''
    Write-Host "$($script:Passed) reussis, $($script:Failed) echoues"
    if ($script:Failed -gt 0) { exit 1 }
}

Main