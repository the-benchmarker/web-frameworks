[CmdletBinding()]
param(
    [Parameter(Position = 0)]
    [string]$Selection
)

$env:Path += ";C:\Program Files (x86)\GnuWin32\bin"

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$BaseDir = Split-Path -Parent $MyInvocation.MyCommand.Definition

function Invoke-Checked {
    param(
        [Parameter(Mandatory = $true)]
        [string]$Command,
        [Parameter(Mandatory = $false)]
        [string[]]$Arguments = @()
    )

    & $Command @Arguments
    $exitCode = $LASTEXITCODE
    if ($exitCode -ne 0) {
        throw "$Command exited with code $exitCode."
    }
}

function Invoke-MakeTarget {
    param(
        [Parameter(Mandatory = $true)]
        [string]$Makefile,
        [Parameter(Mandatory = $true)]
        [string]$Target
    )

    $makeShellArgument = "SHELL=$($MakeShell -replace '\\', '/')"
    & make $makeShellArgument -f $Makefile $Target 2>&1 | Out-Host
    return $LASTEXITCODE
}

function Get-GitBashPath {
    $gitPath = (Get-Command git.exe -ErrorAction SilentlyContinue).Source
    if ([string]::IsNullOrWhiteSpace($gitPath)) {
        throw 'git.exe is required to provide the POSIX shell used by the generated Makefiles.'
    }

    $gitRoot = Split-Path -Parent (Split-Path -Parent $gitPath)
    foreach ($candidate in @(
        (Join-Path $gitRoot 'usr\bin\bash.exe'),
        (Join-Path $gitRoot 'bin\bash.exe')
    )) {
        if (Test-Path -LiteralPath $candidate) {
            return $candidate
        }
    }

    throw "Git Bash was not found below $gitRoot."
}

function Release-TestPort {
    $listeners = @(Get-NetTCPConnection -LocalPort 3000 -State Listen -ErrorAction SilentlyContinue)
    $owners = @($listeners | Select-Object -ExpandProperty OwningProcess -Unique | Where-Object { $_ -gt 0 })

    foreach ($ownerPid in $owners) {
        Write-Host "Releasing TCP port 3000 (process $ownerPid)."
        Stop-Process -Id $ownerPid -Force -ErrorAction Stop
    }

    for ($attempt = 0; $attempt -lt 5; $attempt++) {
        $remaining = @(Get-NetTCPConnection -LocalPort 3000 -State Listen -ErrorAction SilentlyContinue)
        if ($remaining.Count -eq 0) {
            return
        }
        Start-Sleep -Seconds 1
    }

    throw 'TCP port 3000 is still in use.'
}

function Test-BenchmarkServerReady {
    try {
        $response = Invoke-WebRequest -Uri 'http://127.0.0.1:3000/' -Method Get `
            -UseBasicParsing -TimeoutSec 5 -ErrorAction Stop
        return $response.StatusCode -ge 200 -and $response.StatusCode -lt 300
    } catch {
        return $false
    }
}

function Wait-ForBenchmarkServer {
    param([int]$TimeoutSeconds = 120)

    $deadline = (Get-Date).AddSeconds($TimeoutSeconds)
    Write-Host "Waiting for the benchmark server on port 3000 (timeout ${TimeoutSeconds}s)."

    do {
        if (Test-BenchmarkServerReady) {
            Write-Host 'Benchmark server is ready.'
            return
        }
        Start-Sleep -Milliseconds 500
    } while ((Get-Date) -lt $deadline)

    throw "Benchmark server did not become ready within ${TimeoutSeconds}s."
}

function Get-FrameworkDirectories {
    param([string]$RequestedSelection)

    $directories = @()
    if ([string]::IsNullOrWhiteSpace($RequestedSelection)) {
        $languageDirectories = @(Get-ChildItem -LiteralPath $BaseDir -Directory)
        foreach ($languageDirectory in $languageDirectories) {
            $directories += @(Get-ChildItem -LiteralPath $languageDirectory.FullName -Directory |
                Where-Object { Test-Path -LiteralPath (Join-Path $_.FullName 'config.yaml') })
        }
    } else {
        $normalizedSelection = $RequestedSelection.Trim() -replace '^[.][\\/]', ''
        $normalizedSelection = $normalizedSelection.TrimEnd([char[]]([IO.Path]::DirectorySeparatorChar + [IO.Path]::AltDirectorySeparatorChar))
        $parts = @($normalizedSelection -split '[\\/]')
        if ($parts.Count -gt 2 -or $parts[0].Length -eq 0) {
            throw "Illegal selection '$RequestedSelection'. Use <language> or <language>/<framework>."
        }

        $languageDirectory = Join-Path $BaseDir $parts[0]
        if ($parts.Count -eq 1) {
            $directories = @(Get-ChildItem -LiteralPath $languageDirectory -Directory |
                Where-Object { Test-Path -LiteralPath (Join-Path $_.FullName 'config.yaml') })
        } else {
            $frameworkDirectory = Join-Path $languageDirectory $parts[1]
            if (-not (Test-Path -LiteralPath (Join-Path $frameworkDirectory 'config.yaml'))) {
                throw "Framework configuration not found: $RequestedSelection"
            }
            $directories = @(Get-Item -LiteralPath $frameworkDirectory)
        }
    }

    return @($directories |
        Where-Object { $_.FullName -notmatch '[\\/]imi-swoole([\\/]|$)' } |
        Sort-Object FullName)
}

$hadProvider = Test-Path Env:PROVIDER
$previousProvider = $env:PROVIDER
$hadCpuSet = Test-Path Env:CPUSET
$previousCpuSet = $env:CPUSET
$failedTests = @()

try {
    Push-Location $BaseDir

    foreach ($commandName in @('bundle', 'git.exe', 'make', 'podman')) {
        if (-not (Get-Command $commandName -ErrorAction SilentlyContinue)) {
            throw "$commandName is required and was not found on PATH."
        }
    }
    $MakeShell = Get-GitBashPath
    $gitBashBin = Split-Path -Parent $MakeShell
    $env:Path = "$gitBashBin;$env:Path"

    # Regenerate all Makefiles with the Windows-safe backend settings. CPUSET
    # is normally enabled through .env, but this runner deliberately disables
    # it because Podman/crun on Windows does not expose the cpuset controller.
    $env:PROVIDER = 'podman'
    $env:CPUSET = 'false'
    Invoke-Checked 'bundle' @('exec', 'rake', 'config')

    $frameworkDirectories = @(Get-FrameworkDirectories $Selection)
    if ($frameworkDirectories.Count -eq 0) {
        throw 'No framework configuration matched the selection.'
    }

    foreach ($frameworkDirectory in $frameworkDirectories) {
        $relativeDirectory = $frameworkDirectory.FullName.Substring($BaseDir.Length).TrimStart([char[]]'\')
        Write-Host "*********** $relativeDirectory *************"

        Release-TestPort

        $makefile = Join-Path $frameworkDirectory.FullName '.Makefile'
        $buildCode = Invoke-MakeTarget $makefile 'build'
        if ($buildCode -ne 0) {
            throw "Build failed for $relativeDirectory (exit code $buildCode)."
        }

        try {
            Wait-ForBenchmarkServer
            $testCode = Invoke-MakeTarget $makefile 'test'
            if ($testCode -eq 0) {
                Write-Host "Tests passed for $relativeDirectory."
            } else {
                Write-Warning "Failure in $relativeDirectory (test exit code $testCode)."
                $failedTests += $relativeDirectory
            }
        } finally {
            $unbuildCode = Invoke-MakeTarget $makefile 'unbuild'
            if ($unbuildCode -ne 0) {
                Write-Warning "Unbuild failed for $relativeDirectory (exit code $unbuildCode)."
            }
        }
    }

    if ($failedTests.Count -gt 0) {
        throw "Tests failed for: $($failedTests -join ', ')."
    }
} finally {
    if ($hadProvider) {
        $env:PROVIDER = $previousProvider
    } else {
        Remove-Item Env:PROVIDER -ErrorAction SilentlyContinue
    }
    if ($hadCpuSet) {
        $env:CPUSET = $previousCpuSet
    } else {
        Remove-Item Env:CPUSET -ErrorAction SilentlyContinue
    }
    Pop-Location -ErrorAction SilentlyContinue
}
