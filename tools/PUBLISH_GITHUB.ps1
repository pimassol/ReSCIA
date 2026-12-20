# Creates a private repository, pushes the curated project, then makes it public.
# No password or token is stored in this script. Authentication uses gh's browser flow.
param(
    [string]$ProjectPath = (Split-Path -Parent $PSScriptRoot),
    [string]$Owner = 'pimassol'
)
$ErrorActionPreference = 'Stop'

function Invoke-Checked {
    param([string]$Program, [string[]]$NativeArguments)
    $previous = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    try { & $Program @NativeArguments; $exit = $LASTEXITCODE }
    finally { $ErrorActionPreference = $previous }
    if ($exit -ne 0) { throw "Comando non riuscito: $Program $($NativeArguments -join ' ')" }
}
function Invoke-Probe {
    param([string]$Program, [string[]]$NativeArguments)
    $previous = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    try { $text = (& $Program @NativeArguments 2>&1 | Out-String); $exit = $LASTEXITCODE }
    finally { $ErrorActionPreference = $previous }
    [pscustomobject]@{ ExitCode = $exit; Text = $text.Trim() }
}
function Ensure-Program {
    param([string]$Program, [string]$WingetId)
    if (Get-Command $Program -ErrorAction SilentlyContinue) { return }
    if (-not (Get-Command winget -ErrorAction SilentlyContinue)) {
        throw "Installa $Program e riapri PowerShell. Git: https://git-scm.com/download/win ; gh: https://cli.github.com/"
    }
    Write-Host "Installazione di $Program tramite winget..."
    Invoke-Checked 'winget' @('install','--id',$WingetId,'--exact','--source','winget')
    $env:Path = [Environment]::GetEnvironmentVariable('Path','Machine') + ';' +
                [Environment]::GetEnvironmentVariable('Path','User') + ';' + $env:Path
    if (-not (Get-Command $Program -ErrorAction SilentlyContinue)) {
        throw "$Program installato: riapri PowerShell ed esegui di nuovo lo script."
    }
}

$ProjectPath = (Resolve-Path -LiteralPath $ProjectPath).Path
$description = Join-Path $ProjectPath 'DESCRIPTION'
if (-not (Test-Path -LiteralPath $description)) { throw 'DESCRIPTION non trovato.' }
if ((Get-Content -LiteralPath $description -Raw) -notmatch '(?m)^Package:\s*ReSCIA\s*$') {
    throw 'La directory selezionata non contiene il pacchetto ReSCIA.'
}
$SelectedPaths = @(
    '.gitignore','.gitattributes','.Rbuildignore','.github','DESCRIPTION','NAMESPACE',
    'ReSCIA.Rproj','README.md','README_IT.md','NEWS.md','CITATION.cff','COPYING',
    'CONTRIBUTING.md','GITHUB_SETUP_IT.md','R','src','man','tests','inst','docs',
    'vignettes','tools'
)
foreach ($path in $SelectedPaths) {
    if (-not (Test-Path -LiteralPath (Join-Path $ProjectPath $path))) {
        throw "Manca il materiale del progetto: $path"
    }
}
Ensure-Program 'git' 'Git.Git'
Ensure-Program 'gh' 'GitHub.cli'

$previousHost = $env:GH_HOST
$env:GH_HOST = 'github.com'
try {
    $authentication = Invoke-Probe 'gh' @('auth','status','--hostname','github.com')
    if ($authentication.ExitCode -ne 0) {
        Write-Host 'Segui le istruzioni di GitHub CLI e completa l''accesso nel browser.'
        Invoke-Checked 'gh' @('auth','login','--hostname','github.com',
                             '--git-protocol','https','--web','--scopes','workflow')
    } elseif ($authentication.Text -notmatch '\bworkflow\b') {
        Invoke-Checked 'gh' @('auth','refresh','--hostname','github.com','--scopes','workflow')
    }
    $login = Invoke-Probe 'gh' @('api','user','--jq','.login')
    if ($login.ExitCode -ne 0) { throw 'Impossibile verificare l''account GitHub.' }
    if ($login.Text -ine $Owner) {
        throw "Account attivo: $($login.Text). Questo progetto e' configurato per $Owner. Seleziona l'account corretto."
    }
    Invoke-Checked 'gh' @('auth','setup-git','--hostname','github.com')

    $fullName = "$Owner/ReSCIA"
    $remoteUrl = "https://github.com/$fullName.git"
    if (-not (Test-Path -LiteralPath (Join-Path $ProjectPath '.git'))) {
        Invoke-Checked 'git' @('-C',$ProjectPath,'init','-b','main')
    }
    $branch = Invoke-Probe 'git' @('-C',$ProjectPath,'branch','--show-current')
    if ($branch.ExitCode -ne 0 -or $branch.Text -ne 'main') {
        throw 'Il ramo locale atteso e'' main. Controlla il repository prima di continuare.'
    }
    $origin = Invoke-Probe 'git' @('-C',$ProjectPath,'remote','get-url','origin')
    if ($origin.ExitCode -eq 0 -and $origin.Text.TrimEnd('/') -ine $remoteUrl -and
        $origin.Text.TrimEnd('/') -ine "https://github.com/$fullName") {
        throw "Il remoto origin punta altrove: $($origin.Text). Nessuna pubblicazione effettuata."
    }
    Invoke-Checked 'git' @('-C',$ProjectPath,'config','user.name','Pierpaolo Massoli')
    Invoke-Checked 'git' @('-C',$ProjectPath,'config','user.email','pimassol@istat.it')
    Invoke-Checked 'git' (@('-C',$ProjectPath,'add','--') + $SelectedPaths)
    $difference = Invoke-Probe 'git' @('-C',$ProjectPath,'diff','--cached','--quiet')
    if ($difference.ExitCode -eq 1) {
        Invoke-Checked 'git' @('-C',$ProjectPath,'commit','-m','Prepare ReSCIA source, vignettes and documentation')
    } elseif ($difference.ExitCode -ne 0) { throw 'Controllo del commit non riuscito.' }
    $head = Invoke-Probe 'git' @('-C',$ProjectPath,'rev-parse','--verify','HEAD')
    if ($head.ExitCode -ne 0) { throw 'Nessun commit locale disponibile.' }

    $repository = Invoke-Probe 'gh' @('api',"repos/$fullName")
    if ($repository.ExitCode -ne 0) {
        if ($repository.Text -notmatch 'HTTP 404|"status"\s*:\s*"?404') {
            throw "Impossibile verificare il repository: $($repository.Text)"
        }
        Write-Host "Creazione del repository privato $fullName..."
        Invoke-Checked 'gh' @('repo','create',$fullName,'--private','--description',
          'An R-based evolution of SCIA for statistical data editing and imputation')
    }
    if ($origin.ExitCode -ne 0) {
        Invoke-Checked 'git' @('-C',$ProjectPath,'remote','add','origin',$remoteUrl)
    }
    Write-Host 'Push del progetto sul ramo main...'
    Invoke-Checked 'git' @('-C',$ProjectPath,'push','--set-upstream','origin','main')
    $uploaded = Invoke-Probe 'gh' @('api',"repos/$fullName/commits/main",'--jq','.sha')
    if ($uploaded.ExitCode -ne 0 -or $uploaded.Text -ne $head.Text) {
        throw 'La revisione remota non coincide con il commit locale. Visibilita'' non modificata.'
    }
    $state = Invoke-Probe 'gh' @('api',"repos/$fullName")
    if ($state.ExitCode -ne 0) { throw 'Impossibile verificare la visibilita''.' }
    $metadata = $state.Text | ConvertFrom-Json
    if ($metadata.private) {
        Write-Host 'Push verificato. Il repository viene reso pubblico...'
        $visibilityArguments = @('repo','edit',$fullName,'--visibility','public')
        $help = Invoke-Probe 'gh' @('repo','edit','--help')
        if ($help.Text -match '--accept-visibility-change-consequences') {
            $visibilityArguments += '--accept-visibility-change-consequences'
        }
        Invoke-Checked 'gh' $visibilityArguments
    }
    $final = Invoke-Probe 'gh' @('api',"repos/$fullName")
    if ($final.ExitCode -ne 0) { throw 'Verifica finale del repository non riuscita.' }
    $metadata = $final.Text | ConvertFrom-Json
    if ($metadata.private) { throw 'Il repository risulta ancora privato.' }
    Write-Host "`nRepository pubblico: $($metadata.html_url)" -ForegroundColor Green
    Write-Host "Cartella locale: $ProjectPath"
} finally {
    $env:GH_HOST = $previousHost
}
