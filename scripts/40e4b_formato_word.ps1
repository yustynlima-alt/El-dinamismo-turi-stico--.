$ErrorActionPreference = "Stop"

$raiz = Split-Path -Parent $PSScriptRoot
Set-Location -LiteralPath $raiz

Write-Host "===================================="
Write-Host "40E-4B. FORMATO DEFINITIVO WORD"
Write-Host "===================================="

# =====================================================
# 1. COMPROBAR QUE WORD ESTE CERRADO
# =====================================================

if (Get-Process WINWORD -ErrorAction SilentlyContinue) {
    throw "Cierra Microsoft Word antes de continuar."
}

$archivos = @(Get-ChildItem "_book" -Filter "*.docx" -File)

if ($archivos.Count -ne 1) {
    throw "Se esperaba exactamente un documento Word."
}

$original = $archivos[0].FullName

# =====================================================
# 2. RESPALDAR DOCUMENTO
# =====================================================

$fecha = Get-Date -Format "yyyyMMdd_HHmmss"

$respaldo = Join-Path $raiz "respaldo\antes_40E4B_$fecha"

New-Item -ItemType Directory -Path $respaldo | Out-Null

$copia = Join-Path $respaldo $archivos[0].Name

Copy-Item -LiteralPath $original -Destination $copia

$hashOriginal = (Get-FileHash -LiteralPath $original).Hash
$hashCopia = (Get-FileHash -LiteralPath $copia).Hash

if ($hashOriginal -ne $hashCopia) {
    throw "El respaldo no coincide."
}

Write-Host "Respaldo verificado: $respaldo"

$temporal = Join-Path $respaldo "documento_formateado.docx"

Copy-Item -LiteralPath $original -Destination $temporal

# =====================================================
# 3. ABRIR COPIA DE TRABAJO
# =====================================================

$word = $null
$doc = $null

try {

    $word = New-Object -ComObject Word.Application

    $word.Visible = $false
    $word.DisplayAlerts = 0
    $word.AutomationSecurity = 3

    $doc = $word.Documents.Open($temporal)

    $tablasAntes = $doc.Tables.Count
    $figurasAntes = $doc.InlineShapes.Count
    $ecuacionesAntes = $doc.OMaths.Count

    if ($tablasAntes -ne 11 -or $figurasAntes -ne 10) {
        throw "El inventario inicial no coincide."
    }

    $contenidoTablas = @()

    foreach ($tabla in $doc.Tables) {
        $contenidoTablas += $tabla.Range.Text
    }

    if ($doc.TablesOfContents.Count -ne 1) {
        throw "No se encontro el indice automatico esperado."
    }

    # =================================================
    # 4. NUMERACION DE PAGINAS
    # =================================================

    Write-Host "Agregando numeracion de paginas..."

    for ($i = 1; $i -le $doc.Sections.Count; $i++) {

        $seccion = $doc.Sections.Item($i)

        $seccion.PageSetup.DifferentFirstPageHeaderFooter = 0
        $seccion.PageSetup.OddAndEvenPagesHeaderFooter = 0

        $pie = $seccion.Footers.Item(1)

        if ($i -gt 1) {
            $pie.LinkToPrevious = $true
        }

        if ($pie.PageNumbers.Count -eq 0) {
            $null = $pie.PageNumbers.Add(1, $true)
        }

        $pie.PageNumbers.RestartNumberingAtSection = ($i -eq 1)

        if ($i -eq 1) {
            $pie.PageNumbers.StartingNumber = 1
        }

    }

    # =================================================
    # 5. MANTENER TITULOS JUNTO A LAS TABLAS
    # =================================================

    Write-Host "Corrigiendo titulos de tablas..."

    $titulos = 0

    foreach ($parrafo in $doc.Paragraphs) {

        $texto = $parrafo.Range.Text.Trim()

        if ($texto -match '^\s*Tabla\s+\d+\.') {

            $parrafo.Format.KeepWithNext = -1
            $parrafo.Format.KeepTogether = -1

            $titulos++

        }

    }

    # =================================================
    # 6. FORMATO DE TABLAS
    # =================================================

    Write-Host "Corrigiendo distribucion de tablas..."

    foreach ($tabla in $doc.Tables) {

        $tabla.Rows.AllowBreakAcrossPages = 0

        $tabla.Rows.Item(1).HeadingFormat = -1

        $tabla.Rows.Item(1).Range.ParagraphFormat.KeepWithNext = -1

    }

    # =================================================
    # 7. MEJORAR TAMANO DE FIGURAS
    # =================================================

    Write-Host "Revisando dimensiones de figuras..."

    $figurasAmpliadas = 0

    foreach ($figura in $doc.InlineShapes) {

        $pagina = $figura.Range.Sections.Item(1).PageSetup

        $anchoDisponible = (
            $pagina.PageWidth -
            $pagina.LeftMargin -
            $pagina.RightMargin - 8
        )

        $altoDisponible = (
            $pagina.PageHeight -
            $pagina.TopMargin -
            $pagina.BottomMargin
        ) * 0.70

        if ($figura.Width -gt 0 -and $figura.Height -gt 0) {

            $proporcion = $figura.Height / $figura.Width

            $anchoObjetivo = [Math]::Min(
                $anchoDisponible,
                $altoDisponible / $proporcion
            )

            if ($anchoObjetivo -gt ($figura.Width + 2)) {

                $figura.LockAspectRatio = -1

                $figura.Width = [single]$anchoObjetivo

                $figurasAmpliadas++

            }

        }

    }

    # =================================================
    # 8. ACTUALIZAR INDICE
    # =================================================

    Write-Host "Actualizando tabla de contenidos..."

    $doc.Repaginate()

    foreach ($indice in $doc.TablesOfContents) {

        $indice.IncludePageNumbers = $true
        $indice.RightAlignPageNumbers = $true

        $indice.Update()

    }

    $doc.Repaginate()

    foreach ($indice in $doc.TablesOfContents) {
        $indice.UpdatePageNumbers()
    }

    $doc.Repaginate()

    # =================================================
    # 9. VALIDAR CONTENIDO
    # =================================================

    $tablasDespues = $doc.Tables.Count
    $figurasDespues = $doc.InlineShapes.Count
    $ecuacionesDespues = $doc.OMaths.Count

    $contenidoNuevo = @()

    foreach ($tabla in $doc.Tables) {
        $contenidoNuevo += $tabla.Range.Text
    }

    $tablasIntactas = (
        ($contenidoTablas -join "`n") -ceq
        ($contenidoNuevo -join "`n")
    )

    $indiceActualizado = (
        $doc.TablesOfContents.Item(1).Range.Text.Trim().Length -gt 100
    )

    $paginasNumeradas = (
        $doc.Sections.Item(1).Footers.Item(1).PageNumbers.Count -gt 0
    )

    $controles = @(

        [PSCustomObject]@{
            Control = "11 tablas conservadas"
            Correcto = ($tablasDespues -eq 11)
        }

        [PSCustomObject]@{
            Control = "Contenido de tablas intacto"
            Correcto = $tablasIntactas
        }

        [PSCustomObject]@{
            Control = "10 figuras conservadas"
            Correcto = ($figurasDespues -eq 10)
        }

        [PSCustomObject]@{
            Control = "Ecuaciones conservadas"
            Correcto = ($ecuacionesAntes -eq $ecuacionesDespues)
        }

        [PSCustomObject]@{
            Control = "Indice actualizado"
            Correcto = $indiceActualizado
        }

        [PSCustomObject]@{
            Control = "Numeracion incorporada"
            Correcto = $paginasNumeradas
        }

        [PSCustomObject]@{
            Control = "11 titulos de tabla detectados"
            Correcto = ($titulos -eq 11)
        }

    )

    Write-Host ""
    Write-Host "===== CONTROLES DE FORMATO ====="

    $controles | Format-Table -AutoSize

    $controles | Export-Csv `
        "resultados/auditoria/controles_40e4b.csv" `
        -NoTypeInformation -Encoding UTF8

    $fallidos = @(
        $controles | Where-Object { -not $_.Correcto }
    )

    if ($fallidos.Count -gt 0) {
        throw "Existen controles pendientes. Se conserva el Word original."
    }

    # =================================================
    # 10. GUARDAR WORD Y PDF PARA REVISION
    # =================================================

    # 40E-5: FORMATO INDEPENDIENTE DEL PDF
    $log = Join-Path $respaldo 'etapas_formato.log'
    function Etapa($mensaje) {
        $linea = "$(Get-Date -Format o) $mensaje"
        Add-Content -LiteralPath $log -Value $linea -Encoding UTF8
        Write-Host $linea
    }
    Etapa 'INICIO GUARDADO DOCX'
    $doc.Save()
    Etapa 'DOCX GUARDADO'
    [PSCustomObject]@{
        Paginas = ''
        Tablas = $tablasDespues
        Figuras = $figurasDespues
        Ecuaciones = $ecuacionesDespues
        Titulos = $titulos
        FigurasAmpliadas = $figurasAmpliadas
        ControlesCorrectos = $controles.Count
        Estado = 'Copia guardada; sustitucion pendiente'
        PDF = 'Exportacion independiente'
    } | Export-Csv -LiteralPath (Join-Path $respaldo 'resumen_formato.csv') -NoTypeInformation -Encoding UTF8
    Etapa 'INICIO CIERRE DOCX'
    $doc.Close(0)
    $null = [Runtime.InteropServices.Marshal]::FinalReleaseComObject($doc)
    $doc = $null
    Etapa 'DOCX CERRADO; INICIO CIERRE WORD'
    $word.Quit(0)
    $null = [Runtime.InteropServices.Marshal]::FinalReleaseComObject($word)
    $word = $null
    Etapa 'WORD CERRADO'
    if ((Get-FileHash -LiteralPath $original).Hash -ne $hashOriginal) {
        throw 'El original cambio durante el procedimiento.'
    }
    $hashTemporal = (Get-FileHash -LiteralPath $temporal).Hash
    Copy-Item -LiteralPath $temporal -Destination $original -Force
    if ((Get-FileHash -LiteralPath $original).Hash -ne $hashTemporal) {
        throw 'La sustitucion no coincide con la copia de trabajo.'
    }
    Etapa 'SUSTITUCION VERIFICADA'
    [PSCustomObject]@{
        Paginas = ''
        Tablas = $tablasDespues
        Figuras = $figurasDespues
        Ecuaciones = $ecuacionesDespues
        Titulos = $titulos
        FigurasAmpliadas = $figurasAmpliadas
        ControlesCorrectos = $controles.Count
        Estado = 'DOCX sustituido y verificado'
        PDF = 'Exportacion independiente'
    } | Export-Csv -LiteralPath (Join-Path $raiz 'resultados/auditoria/resumen_40e4b.csv') -NoTypeInformation -Encoding UTF8
    Etapa 'FORMATO COMPLETADO; PDF NO EJECUTADO'
}
finally {
    try {
        if ($null -ne $doc) {
            try { $doc.Close(0) } finally { $null = [Runtime.InteropServices.Marshal]::FinalReleaseComObject($doc); $doc = $null }
        }
    } finally {
        if ($null -ne $word) {
            try { $word.Quit(0) } finally { $null = [Runtime.InteropServices.Marshal]::FinalReleaseComObject($word); $word = $null }
        }
    }
}