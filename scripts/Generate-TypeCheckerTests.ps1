
$ErrorActionPreference = "Stop"

# Diretórios do projeto
$projectRoot = Split-Path -Parent $PSScriptRoot
$casesDir = Join-Path $projectRoot "tests/type_checker/cases"
$outputDir = Join-Path $projectRoot "tests/type_checker/generated"

New-Item -ItemType Directory -Force -Path $outputDir | Out-Null

# Executa o parser e captura a AST
function Get-TypeCheckerOutput {
    param(
        [string]$Source
    )

    $psi = New-Object System.Diagnostics.ProcessStartInfo
    $psi.FileName = "cabal"
    $psi.Arguments = "run -v0 typechecker-tests"
    $psi.WorkingDirectory = $projectRoot
    $psi.UseShellExecute = $false
    $psi.RedirectStandardInput = $true
    $psi.RedirectStandardOutput = $true
    $psi.RedirectStandardError = $true
    $psi.CreateNoWindow = $true

    $process = New-Object System.Diagnostics.Process
    $process.StartInfo = $psi

    [void]$process.Start()

    $stdoutTask = $process.StandardOutput.ReadToEndAsync()
    $stderrTask = $process.StandardError.ReadToEndAsync()

    $process.StandardInput.WriteLine($Source)
    $process.StandardInput.Close()

    $process.WaitForExit()

    $result = @{
        Stdout   = $stdoutTask.Result.TrimEnd("`r", "`n")
        Stderr   = $stderrTask.Result.TrimEnd("`r", "`n")
        ExitCode = $process.ExitCode
    }

    $process.Dispose()

    return $result
}

# Percorre os arquivos de casos
$files = Get-ChildItem -Path $casesDir -Filter "*.txt" -File |
    Sort-Object Name

foreach ($file in $files) {

    Write-Host "Gerando testes: $($file.Name)"
    
    $expectFailure = $file.BaseName -eq "invalid_types"

    $content = Get-Content -LiteralPath $file.FullName -Raw

    # Separa os programas pelo delimitador ---
    $cases = $content -split '(?m)^[ \t]*---[ \t]*$'

    $testContent = ""
    $caseNumber = 0

    foreach ($case in $cases) {

        $source = $case.Trim()

        if ([string]::IsNullOrWhiteSpace($source)) {
            continue
        }

        $caseNumber++

        Write-Host "  Caso $caseNumber"

        $result = Get-TypeCheckerOutput -Source $source

        if ($expectFailure) {
            $expectedOutput = $result.Stderr
            $expectedExitCode = "!= 0"

            if ($result.ExitCode -eq 0) {
                throw "Caso $caseNumber deveria falhar, mas passou!"
            }
        }
        else {
            $expectedOutput = $result.Stdout
            $expectedExitCode = "0"

            if ($result.ExitCode -ne 0) {
                throw "Caso $caseNumber deveria passar, mas falhou:`n$($result.Stderr)"
            }
        }

        $testContent += @"
# $($file.BaseName) - Caso $caseNumber
<
$source
`$ cabal run -v0 typechecker-tests
>
$expectedOutput
>= $expectedExitCode


"@
    }

    $outputPath = Join-Path $outputDir "$($file.BaseName).test"

    [System.IO.File]::WriteAllText(
        $outputPath,
        $testContent,
        (New-Object System.Text.UTF8Encoding($false))
    )
}

Write-Host ""
Write-Host "Testes gerados com sucesso!"
