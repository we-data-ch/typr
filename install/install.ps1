#requires -Version 5.1
<#
.SYNOPSIS
    TypR - installation en une commande (Windows).

.DESCRIPTION
    powershell -c "irm https://we-data-ch.github.io/typr.github.io/install/install.ps1 | iex"

    Le format est .zip et non .tar.gz : Expand-Archive est le seul outil
    d'extraction present sur un Windows sans rien installer, alors qu'il
    faudrait tar.exe (livre a partir de Windows 10 1803, absent de Windows 7/8.1
    et de Windows Server 2012).

    Cible %LOCALAPPDATA%\Programs\typr : convention utilisateur moderne, aucun
    droit administrateur. Le PATH utilisateur est mis a jour par registre, donc
    il ne prend effet qu'au prochain terminal - le script le dit, et met
    egalement a jour $env:Path de la session courante pour que `typr --version`
    fonctionne immediatement.

    Le binaire n'est pas signe. Un fichier pose par Expand-Archive ne porte pas
    l'attribut Mark-of-the-Web (seuls les navigateurs et les zip telecharges en
    le posent) : pas de SmartScreen, contrairement a un executable telecharge
    puis double-clique.

.PARAMETER Version
    Tag a installer (ex. v0.5.12). Par defaut, la derniere version stable.

.PARAMETER Channel
    stable (defaut) ou beta.

.PARAMETER DryRun
    Affiche ce qui serait fait, ne telecharge rien.

.PARAMETER Gnu
    Sans effet sur Windows ; accepte pour que la meme ligne de commande
    fonctionne sur les deux scripts.

.NOTES
    Rien n'est ecrit hors de %LOCALAPPDATA% et aucun privilege administrateur
    n'est requis.
#>

[CmdletBinding()]
param(
    [string] $Version,
    [ValidateSet('stable', 'beta')]
    [string] $Channel = 'stable',
    [switch] $DryRun,
    [switch] $Gnu
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

# ---------------------------------------------------------------------------
# Configuration
#
# Les variables d'environnement ci-dessous sont surchargees par les tests, qui
# servent une release locale : sans cela, tester le refus d'un SHA falsifie
# supposerait de falsifier une vraie release publiee.
# ---------------------------------------------------------------------------
$Repo  = if ($env:TYPR_INSTALL_REPO)  { $env:TYPR_INSTALL_REPO }  else { 'we-data-ch/typr' }
$Origin = if ($env:TYPR_INSTALL_ORIGIN) { $env:TYPR_INSTALL_ORIGIN } else { 'https://github.com' }
$Docs  = if ($env:TYPR_INSTALL_DOCS)  { $env:TYPR_INSTALL_DOCS }  else { 'https://we-data-ch.github.io/typr.github.io' }

$DownloadBase = "$Origin/$Repo/releases/download"
$LatestUrl    = "$Origin/$Repo/releases/latest"
$ReleasesFeed = "$Origin/$Repo/releases.atom"

$Verify = if ($env:TYPR_INSTALL_VERIFY) { $env:TYPR_INSTALL_VERIFY } else { '1' }
if ($Verify -notin @('0', '1')) {
    Write-Error "TYPR_INSTALL_VERIFY doit valoir 0 ou 1 (recu : '$Verify')."
    exit 2
}

$script:TempDir = $null

# `exit` ne passe pas par le `trap`, qui ne voit que les erreurs : le dossier
# temporaire est donc nettoye explicitement ici. Sans cela, chaque echec laissait
# une archive a moitie telechargee dans %TEMP%.
function Stop-Install {
    param([string] $Message, [int] $Code = 1)
    Remove-TempDir
    Write-Host "typr-install : $Message" -ForegroundColor Red
    exit $Code
}

function Step { param([string] $Message) Write-Host "-> $Message" }
function Note { param([string] $Message) Write-Host "  $Message" }
function Warn {
    param([string] $Message)
    Write-Host "typr-install : attention : $Message" -ForegroundColor Yellow
}

function Remove-TempDir {
    if ($script:TempDir -and (Test-Path -LiteralPath $script:TempDir)) {
        Remove-Item -LiteralPath $script:TempDir -Recurse -Force -ErrorAction SilentlyContinue
    }
}

# Nettoyage du dossier temporaire en cas d'erreur, avec un code de retour non
# nul : sous `irm | iex`, un `exit 0` ferait croire a une installation reussie.
trap {
    Remove-TempDir
    Write-Error $_
    exit 1
}

# ---------------------------------------------------------------------------
# HTTP
#
# Windows PowerShell 5.1 ne charge pas System.Net.Http au demarrage : sans
# Add-Type, `[System.Net.Http.HttpClientHandler]` echoue avec "Unable to find
# type". PowerShell 7 l'a toujours. On charge l'assembly a la premiere
# utilisation, et seulement si le type manque : un Add-Type inutile peut
# echouer sur un runtime qui a deja l'assemblee.
function Initialize-Http {
    if ('System.Net.Http.HttpClient' -as [type]) { return }

    try {
        Add-Type -AssemblyName System.Net.Http -ErrorAction Stop | Out-Null
    }
    catch {
        Stop-Install "System.Net.Http est introuvable : $($_.Exception.Message)`n  Windows PowerShell 5.1 doit pouvoir charger cette assembly ;`n  verifiez que .NET Framework 4.5 ou plus recent est installe."
    }

    if (-not ('System.Net.Http.HttpClient' -as [type])) {
        Stop-Install "System.Net.Http a ete charge, mais le type HttpClient reste introuvable."
    }
}

# `HttpClient` plutot que `Invoke-WebRequest` : la classe .NET Framework est
# presente a l'identique dans Windows PowerShell 5.1 et PowerShell 7, alors que
# les parametres des cmdlets ont diverge entre les deux - `-UseBasicParsing`
# n'a pas le meme sens partout, et `-MaximumRedirection 0` se comporte
# differemment, ou n'existe pas. Ici il n'y a aucun drapeau a se tromper.
function New-Client {
    param([bool] $AllowRedirect = $true)
    Initialize-Http
    $handler = [System.Net.Http.HttpClientHandler]::new()
    $handler.AllowAutoRedirect = $AllowRedirect
    $client = [System.Net.Http.HttpClient]::new($handler)
    $client.DefaultRequestHeaders.UserAgent.ParseAdd('typr-install')
    return $client
}

function Get-RedirectLocation {
    param([string] $Url)

    # On veut l'en-tete de redirection, pas la destination : c'est lui qui porte
    # le tag, et `/releases/latest` exclut les prereleases - exactement la
    # semantique du canal stable, sans dependre de jq ni de l'API GitHub.
    $client = New-Client -AllowRedirect $false
    try {
        $request = [System.Net.Http.HttpRequestMessage]::new(
            [System.Net.Http.HttpMethod]::Head, $Url)
        $response = $client.SendAsync($request).GetAwaiter().GetResult()
        if ($null -ne $response.Headers.Location) {
            return $response.Headers.Location.ToString()
        }
        return $null
    }
    catch {
        return $null
    }
    finally {
        $client.Dispose()
    }
}

function Get-String {
    param([string] $Url)

    $client = New-Client
    try {
        $response = $client.GetAsync($Url).GetAwaiter().GetResult()
        $response.EnsureSuccessStatusCode() | Out-Null
        return $response.Content.ReadAsStringAsync().GetAwaiter().GetResult()
    }
    finally {
        $client.Dispose()
    }
}

# Renvoie $false au lieu d'appeler Stop-Install : a chaque appelant de dire ce
# que l'absence du fichier signifie.
function Try-Save-File {
    param([string] $Url, [string] $Path)

    # On ecrit dans un fichier temporaire puis on renomme : si le telechargement
    # est interrompu, il ne reste pas un fichier a moitie ecrit sous le nom
    # definitif - l'archive est verifiee avant d'etre installee de toute facon.
    $partial = "$Path.part"
    $client = New-Client
    try {
        $response = $client.GetAsync($Url).GetAwaiter().GetResult()
        $response.EnsureSuccessStatusCode() | Out-Null

        # `$source` et non `$input` : ce dernier est une variable automatique
        # de PowerShell (l'ancien `$input` du pipeline), qui peut etre reecrite
        # par du code tiers charge avant nous - ou par nous, ce qui ferait lire
        # un $null a CopyTo et masquerait le telechargement en " echec ".
        $source = $response.Content.ReadAsStreamAsync().GetAwaiter().GetResult()
        $target = [System.IO.File]::Create($partial)
        try { $source.CopyTo($target) }
        finally { $target.Dispose(); $source.Dispose() }

        if (Test-Path -LiteralPath $Path) { Remove-Item -LiteralPath $Path -Force }
        Move-Item -LiteralPath $partial -Destination $Path -Force

        # Explicite, et non implicite : une fonction PowerShell renvoie ce que
        # son `try` a emis, or un telechargement reussi n'emet rien. Sans ce
        # `return`, Try-Save-File rendrait $null - donc falsy - et l'appelant
        # lirait un succes comme un echec.
        return $true
    }
    catch {
        if (Test-Path -LiteralPath $partial) {
            Remove-Item -LiteralPath $partial -Force -ErrorAction SilentlyContinue
        }
        return $false
    }
    finally {
        $client.Dispose()
    }
}

function Save-File {
    param([string] $Url, [string] $Path)

    if (-not (Try-Save-File $Url $Path)) {
        Stop-Install "telechargement echoue : $Url`n  Verifier le reseau, ou reessayer avec -Version vX.Y.Z."
    }
}

# ---------------------------------------------------------------------------
# Version
# ---------------------------------------------------------------------------
function Resolve-Version {
    if ($Version) {
        $tag = $Version -replace '^v', ''
        return "v$tag"
    }

    if ($Channel -eq 'stable') {
        $location = Get-RedirectLocation $LatestUrl
        if ($location -and $location -match '/tag/(v[^/?#]+)') { return $Matches[1] }
        Stop-Install "impossible de determiner la derniere version stable.`n  URL interrogee : $LatestUrl`n  Pour epingler une version : -Version vX.Y.Z"
    }

    # Le canal beta doit lister les releases et filtrer. Le flux Atom en liste
    # les dix dernieres, prereleases comprises, et se parse sans dependance.
    # Les suffixes sont ceux que release.yml marque `prerelease`.
    $xml = Get-String $ReleasesFeed
    $tags = [regex]::Matches($xml, 'Repository/\d+/(v[^<]+)') |
            ForEach-Object { $_.Groups[1].Value }
    $prerelease = $tags | Where-Object { $_ -match '-(alpha|beta|rc)[.0-9]' } | Select-Object -First 1
    if (-not $prerelease) {
        Stop-Install "aucune prerelease trouvee sur $ReleasesFeed.`n  Le flux Atom ne liste que les dix dernieres releases : si la derniere`n  prerelease est plus ancienne, epinglez-la avec -Channel beta -Version vX.Y.Z"
    }
    return $prerelease
}

function Assert-Tag {
    param([string] $Tag)
    if ($Tag -notmatch '^v[0-9]') {
        Stop-Install "tag illisible : '$Tag' (attendu : vX.Y.Z)." 2
    }
}

function Resolve-Target {
    # Surcharge de test. `PROCESSOR_ARCHITECTURE` n'existe que sous Windows, donc
    # sans cette variable le chemin download -> SHA -> extraction -> PATH ne peut
    # etre exerce que sur un runner Windows. install.sh n'a pas le meme besoin :
    # `uname -m` existe partout ou le script Unix tourne.
    if ($env:TYPR_INSTALL_TARGET) { return $env:TYPR_INSTALL_TARGET }

    # Sous WOW64 (PowerShell 32 bits sur Windows 64), PROCESSOR_ARCHITECTURE
    # vaut x86 et PROCESSOR_ARCHITEW6432 porte le vrai. Sur ARM64, on prend le
    # binaire ARM : Windows l'emule de toute facon s'il ne l'execute pas.
    $arch = $env:PROCESSOR_ARCHITECTURE
    if ($arch -eq 'x86' -and $env:PROCESSOR_ARCHITEW6432) { $arch = $env:PROCESSOR_ARCHITEW6432 }

    switch ($arch) {
        'AMD64' { return 'x86_64-pc-windows-msvc' }
        'ARM64' { return 'aarch64-pc-windows-msvc' }
        'x86'   {
            Stop-Install "TypR ne publie pas de binaire 32 bits (x86).`n  Un Windows 64 bits a normalement PROCESSOR_ARCHITECTURE=AMD64 : si ce`n  n'est pas le cas, le PowerShell ouvert est 32 bits - fermez-le et rouvrez-le."
        }
        default {
            Stop-Install "architecture non supportee : '$arch'.`n  TypR publie des binaires x86_64 et aarch64 pour Windows."
        }
    }
}

function Get-OsName {
    if ($env:OS) { return $env:OS }
    # `$env:OS` n'existe que sous Windows ; sous PowerShell 7 sur Linux/macOS
    # (ou le script est teste), on retombe sur la description .NET.
    if ([System.Runtime.InteropServices.RuntimeInformation]) {
        return [System.Runtime.InteropServices.RuntimeInformation]::OSDescription
    }
    return 'Windows'
}

function Resolve-InstallDir {
    if ($env:TYPR_INSTALL_DIR) { return $env:TYPR_INSTALL_DIR }
    if ($env:LOCALAPPDATA)    { return (Join-Path $env:LOCALAPPDATA 'Programs\typr') }
    Stop-Install "LOCALAPPDATA n'est pas defini : impossible de savoir ou installer.`n  Definissez TYPR_INSTALL_DIR."
}

# ---------------------------------------------------------------------------
# SHA-256
# ---------------------------------------------------------------------------
# `Get-FileHash` est present depuis PowerShell 4.0 : pas de module a charger,
# contrairement a `certutil -hashfile` qui n'est pas garanti sur une image
# serveur minimale.
#
# On isole la seule ligne de checksums.txt qui concerne notre archive, puis on
# compare les empreintes. `sha256sum -c` echouerait ici - l'equivalent Windows
# essaierait de verifier les sept autres archives de la release, non
# telechargees, en sortant un code d'erreur alors que la notre est valide.
function Test-Checksum {
    param([string] $Path, [string] $Name)

    Step 'Verification du SHA-256'

    $sumsPath = Join-Path $script:TempDir 'checksums.txt'
    $sumsUrl = "$DownloadBase/$script:Tag/checksums.txt"
    # `Save-File` dirait " telechargement echoue ", ce qui ne dit pas *ce qui*
    # manque. Ici la reponse est toujours la meme - checksums.txt est introuvable
    # ou le reseau est coupe - et l'utilisateur a besoin de la seconde phrase
    # pour distinguer une release mal publiee d'un pare-feu.
    if (-not (Try-Save-File $sumsUrl $sumsPath)) {
        Stop-Install "checksums.txt introuvable pour $($script:Tag).`n  URL : $sumsUrl`n  Le fichier liste les huit archives de la release ; son absence signifie`n  que la release est incomplete. Verifier aussi le reseau."
    }

    # On filtre sur le NOM, pas sur le couple SHA + nom. Filtrer sur les deux
    # confondrait deux diagnostics tres differents : "ce fichier ne parle pas
    # de notre archive" et "la ligne existe mais son empreinte est illisible".
    # Le second est un fichier corrompu, le premier une release mal publiee.
    # install.sh procede dans le meme ordre, pour que les deux scripts nomment la
    # meme cause de la meme facon.
    $line = Get-Content -LiteralPath $sumsPath |
            Where-Object { $_ -match ('\s+\*?' + [regex]::Escape($Name) + '$') } |
            Select-Object -First 1

    if (-not $line) {
        $received = (Get-Content -LiteralPath $sumsPath) -join "`n"
        Stop-Install "checksums.txt de $($script:Tag) ne contient aucune ligne pour $Name.`n  Fichier recu :`n$received"
    }

    $expected = ($line.Trim() -split '\s+')[0]
    if ($expected -notmatch '^[0-9a-f]{64}$') {
        Stop-Install "ligne malformee dans checksums.txt pour $Name :`n  $line`n  Un SHA-256 fait 64 caracteres hexadecimaux ; trouve '$expected'."
    }

    $actual = (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
    if ($expected -ne $actual) {
        Stop-Install "SHA-256 falsifie pour $Name.`n  attendu $expected`n  obtenu   $actual`n  L'archive a ete supprimee ; rien n'est installe."
    }

    Note "SHA-256 correct ($actual)"
}

# ---------------------------------------------------------------------------
# PATH
# ---------------------------------------------------------------------------
function Test-OnPath {
    param([string] $Dir)

    $full = [System.IO.Path]::GetFullPath($Dir).TrimEnd('\')
    $separator = [System.IO.Path]::PathSeparator
    foreach ($entry in ($env:Path -split [regex]::Escape($separator))) {
        if (-not $entry) { continue }
        $normalized = [System.IO.Path]::GetFullPath($entry.Trim('"')).TrimEnd('\')
        if ($normalized -ieq $full) { return $true }
    }
    return $false
}

# Le PATH utilisateur est ecrit dans le registre : il ne sera pris en compte
# qu'au prochain demarrage de terminal, ce qu'il faut dire explicitement. On
# met aussi a jour $env:Path de la session courante pour que `typr --version`
# fonctionne sans attendre.
function Add-ToUserPath {
    param([string] $Dir)

    $current = [Environment]::GetEnvironmentVariable('Path', 'User')
    if ($null -eq $current) { $current = '' }
    $separator = [System.IO.Path]::PathSeparator

    foreach ($entry in ($current -split [regex]::Escape($separator))) {
        if (-not $entry) { continue }
        if ([System.IO.Path]::GetFullPath($entry.Trim('"')).TrimEnd('\') -ieq $Dir.TrimEnd('\')) {
            return $false
        }
    }

    $new = if ([string]::IsNullOrWhiteSpace($current)) { $Dir } else { "$current$separator$Dir" }
    try {
        [Environment]::SetEnvironmentVariable('Path', $new, 'User')
    }
    catch {
        # Un PATH verrouille par une strategie de groupe refuse l'ecriture. Ce n'est pas
        # fatal : le binaire est installe, seul son acces automatise manque.
        Warn "le PATH utilisateur n'a pas pu etre ecrit : $($_.Exception.Message)"
        Warn "ajoutez manuellement : `$env:Path += ';' + '$Dir'"
        return $false
    }
    return $true
}

function Test-BinaryStart {
    param([string] $Path)

    Step 'Verification de l''installation'
    $output = & $Path '--version' 2>&1
    if ($LASTEXITCODE -eq 0) {
        $output | ForEach-Object { Note "$_" }
        return
    }

    # Le cas mesure en septembre 2026 : l'installation se termine sans erreur,
    # puis `typr --version` echoue. Le dire ici vaut mieux qu'un ticket.
    Write-Host ''
    Warn 'le binaire est installe mais ne demarre pas.'
    Note "Message du binaire : $output"
    Note 'Si celui-ci evoque une DLL introuvable (VCRUNTIME140.dll, ucrtbase.dll),'
    Note "l'artefact n'a pas ete lie statiquement : lire $Docs/install pour le depannage."
    exit 1
}

# ---------------------------------------------------------------------------
# Deroulement
# ---------------------------------------------------------------------------
$script:Tag = Resolve-Version
Assert-Tag $script:Tag
$target = Resolve-Target
$installDir = Resolve-InstallDir

$artifact = "typr-$($script:Tag)-$target.zip"
$url = "$DownloadBase/$($script:Tag)/$artifact"

Step "TypR $($script:Tag)"
Note "systeme   : $(Get-OsName) ($env:PROCESSOR_ARCHITECTURE)"
Note "cible     : $target"
Note "dossier   : $installDir"

if ($Verify -eq '0') { Warn 'verification SHA-256 desactivee (TYPR_INSTALL_VERIFY=0).' }

if ($DryRun) {
    Step 'Simulation - rien ne sera telecharge ni ecrit'
    Note "artefact  : $artifact"
    Note "url       : $url"
    Note "sha256    : $DownloadBase/$($script:Tag)/checksums.txt"
    exit 0
}

if (-not (Test-Path -LiteralPath $installDir)) {
    New-Item -ItemType Directory -Path $installDir -Force | Out-Null
}
if (-not (Test-Path -LiteralPath $installDir)) {
    Stop-Install "impossible de creer $installDir."
}

$script:TempDir = Join-Path ([System.IO.Path]::GetTempPath()) ("typr-install-" + [Guid]::NewGuid().ToString('N'))
New-Item -ItemType Directory -Path $script:TempDir -Force | Out-Null

Step 'Telechargement'
$archivePath = Join-Path $script:TempDir $artifact
Save-File $url $archivePath

if ($Verify -ne '0') {
    Test-Checksum $archivePath $artifact
}
else {
    Step 'Verification du SHA-256'
    Note 'ignoree.'
}

Step 'Extraction'
$extractDir = Join-Path $script:TempDir 'extract'
New-Item -ItemType Directory -Path $extractDir -Force | Out-Null
try {
    Expand-Archive -LiteralPath $archivePath -DestinationPath $extractDir -Force
}
catch {
    Stop-Install "archive illisible : $artifact`n  $($_.Exception.Message)"
}

$exePath = Join-Path $extractDir 'typr.exe'
if (-not (Test-Path -LiteralPath $exePath)) {
    Stop-Install "l'archive $artifact ne contient aucun binaire 'typr.exe'."
}

$targetExe = Join-Path $installDir 'typr.exe'
# Remove-Item puis Copy-Item plutot que Move-Item : un binaire en cours
# d'execution sous Windows ne peut pas etre ecrase, et l'echec serait
# confondu avec un probleme d'ecriture. L'operation reste idempotente.
if (Test-Path -LiteralPath $targetExe) {
    Remove-Item -LiteralPath $targetExe -Force
}
Copy-Item -LiteralPath $exePath -Destination $targetExe -Force

Write-Host ''
Step "TypR $($script:Tag) installe dans $installDir"

if (Test-OnPath $installDir) {
    Test-BinaryStart $targetExe
}
else {
    if (Add-ToUserPath $installDir) {
        $env:Path = "$installDir$([System.IO.Path]::PathSeparator)$env:Path"
        Warn "$installDir a ete ajoute au PATH utilisateur."
        Note 'Il ne sera pris en compte qu''au prochain demarrage d''un terminal.'
        Note 'Celui-ci est a jour : `typr --version` fonctionne des maintenant.'
    }
    Write-Host ''
    Note "Essayez d'abord : $targetExe --version"
}

Remove-TempDir

Write-Host ''
Note "Documentation : $Docs"