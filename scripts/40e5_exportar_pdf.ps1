param([Parameter(Mandatory=$true)][string]$OutputPdf)
$ErrorActionPreference = 'Stop'
$raiz = Split-Path -Parent $PSScriptRoot
if (Get-Process WINWORD -ErrorAction SilentlyContinue) { throw 'Cierra Word normalmente antes de exportar.' }
$docs = @(Get-ChildItem -LiteralPath (Join-Path $raiz '_book') -Filter '*.docx' -File)
if ($docs.Count -ne 1) { throw 'Se esperaba un DOCX principal.' }
$docx = $docs[0].FullName
$destino = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutputPdf)
if ([IO.Path]::GetExtension($destino) -ine '.pdf') { throw 'La salida debe terminar en .pdf.' }
if (Test-Path -LiteralPath $destino) { throw 'El PDF ya existe; elige otro nombre.' }
if (-not (Test-Path -LiteralPath (Split-Path -Parent $destino) -PathType Container)) { throw 'No existe la carpeta de salida.' }
$log = "$destino.log"
function Etapa($mensaje) { $linea = "$(Get-Date -Format o) $mensaje"; Add-Content -LiteralPath $log -Value $linea -Encoding UTF8; Write-Host $linea }
$hash = (Get-FileHash -LiteralPath $docx).Hash
$word = $null; $doc = $null
try {
    Etapa 'INICIO WORD'
    $word = New-Object -ComObject Word.Application
    $word.Visible = $true
    $word.DisplayAlerts = 0
    $word.AutomationSecurity = 3
    Etapa 'ABRIR DOCX SOLO LECTURA'
    $doc = $word.Documents.Open($docx,$false,$true)
    Etapa 'INICIO EXPORTACION PDF'
    $doc.ExportAsFixedFormat($destino,17)
    Etapa 'EXPORTACION TERMINADA'
    if (-not (Test-Path -LiteralPath $destino -PathType Leaf)) { throw 'No se genero el PDF.' }
    $b = [IO.File]::ReadAllBytes($destino)
    if (-not ([Text.Encoding]::ASCII.GetString($b,0,[Math]::Min(8,$b.Length))).StartsWith('%PDF-')) { throw 'Cabecera PDF invalida.' }
    if ((Get-FileHash -LiteralPath $docx).Hash -ne $hash) { throw 'El Word cambio durante la exportacion.' }
    Etapa 'PDF GENERADO; WORD SIN CAMBIOS'
}
finally {
    try {
        if ($null -ne $doc) { try { $doc.Close(0) } finally { $null=[Runtime.InteropServices.Marshal]::FinalReleaseComObject($doc) } }
    } finally {
        if ($null -ne $word) { try { $word.Quit(0) } finally { $null=[Runtime.InteropServices.Marshal]::FinalReleaseComObject($word) } }
    }
}