
$testDir = "tests/interpreter"

$tests = Get-ChildItem -Path $testDir -Filter "*.hsb" -File -Recurse |
    Sort-Object Name

if ($tests.Count -eq 0) {
    Write-Host "Nenhum teste encontrado." -ForegroundColor Yellow
    exit 1
}

$passed = 0
$failed = 0

foreach ($test in $tests) {
    $expectsError = $test.FullName -match "[\\/]errors[\\/]"

    Write-Host "`n========================================" -ForegroundColor Cyan
    Write-Host "TESTE: $($test.Name)" -ForegroundColor Cyan
    Write-Host "========================================" -ForegroundColor Cyan

    Get-Content $test.FullName -Raw | cabal run interpreter-test
    $exitCode = $LASTEXITCODE

    if ($expectsError) {
        if ($exitCode -ne 0) {
            Write-Host "[PASS] $($test.Name) - Erro esperado" -ForegroundColor Green
            $passed++
        }
        else {
            Write-Host "[FAIL] $($test.Name) - Esperava um erro, mas executou com sucesso" -ForegroundColor Red
            $failed++
        }
    }
    else {
        if ($exitCode -eq 0) {
            Write-Host "[PASS] $($test.Name)" -ForegroundColor Green
            $passed++
        }
        else {
            Write-Host "[FAIL] $($test.Name) - Erro inesperado" -ForegroundColor Red
            $failed++
        }
    }
}

Write-Host "`n========== RESUMO ==========" -ForegroundColor Cyan
Write-Host "Passaram: $passed" -ForegroundColor Green
Write-Host "Falharam: $failed" -ForegroundColor Red
Write-Host "Total:    $($tests.Count)"

if ($failed -gt 0) {
    exit 1
}
