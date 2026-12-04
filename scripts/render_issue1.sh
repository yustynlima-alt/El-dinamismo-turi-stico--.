#!/usr/bin/env bash

set -euo pipefail

cd "$(dirname "$0")/.."

powershell.exe -NoProfile -Command \
'if (Get-Process WINWORD -ErrorAction SilentlyContinue) { Write-Host "Cierra Word antes de continuar"; exit 1 }'

echo "===== RENDER HTML Y WORD ====="

quarto render

echo "===== FORMATO EDITORIAL WORD ====="

powershell.exe -NoProfile -NonInteractive -Sta \
-ExecutionPolicy Bypass \
-File "$(cygpath -w "$PWD/scripts/40e4b_formato_word.ps1")"

echo "===================================="
echo "RENDER Y FORMATO COMPLETADOS"
echo "===================================="
