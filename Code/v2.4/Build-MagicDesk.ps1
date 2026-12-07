[CmdletBinding()]
param(
    [ValidateSet('WIN', 'MAC')]
    [string]$Design = 'WIN',
    [switch]$Run
)

$ErrorActionPreference = 'Stop'
$designName = $Design.ToLowerInvariant()
$buildPath = Join-Path $PSScriptRoot 'build'
$constantsPath = Join-Path $PSScriptRoot "Constants_$designName.asm"
$versionMatch = [regex]::Match([IO.File]::ReadAllText($constantsPath), '(?m)^\s*VERSION\s*=\s*"([^"]+)"')
if (-not $versionMatch.Success) { throw "Missing VERSION in $constantsPath" }
# The design suffix in VERSION is represented by .win/.mac in the filename.
$version = $versionMatch.Groups[1].Value -replace '[wm]$', ''
if ($version -notmatch '^[0-9][0-9A-Za-z._-]*$') { throw "Invalid CRT version: $version" }

function Write-BigEndian16 {
    param([System.IO.BinaryWriter]$Writer, [int]$Value)
    $Writer.Write([byte](($Value -shr 8) -band 255))
    $Writer.Write([byte]($Value -band 255))
}

function Write-BigEndian32 {
    param([System.IO.BinaryWriter]$Writer, [int]$Value)
    $Writer.Write([byte](($Value -shr 24) -band 255))
    $Writer.Write([byte](($Value -shr 16) -band 255))
    Write-BigEndian16 $Writer ($Value -band 65535)
}

Push-Location -LiteralPath $PSScriptRoot
try {
    & (Join-Path $PSScriptRoot 'Build-Krill.ps1')
    $acme = (Get-Command acme -CommandType Application -ErrorAction Stop).Source
    New-Item -ItemType Directory -Force -Path $buildPath | Out-Null
    $baseName = "GUI64.$designName"
    $prgPath = Join-Path $buildPath "$baseName.cart.prg"
    $romPath = Join-Path $buildPath "$baseName.magicdesk.bin"
    $crtPath = Join-Path $buildPath "GUI64v$version.$designName.crt"
    $defines = @()
    if ($Design -eq 'MAC') { $defines += '-DMAC=1' }

    & $acme @defines -f cbm -r "build/$baseName.cart.report" --vicelabels "build/$baseName.cart.labels" -o $prgPath 'GUI64.asm'
    if ($LASTEXITCODE -ne 0) { throw "GUI64 $Design assembly failed ($LASTEXITCODE)." }

    $prg = [System.IO.File]::ReadAllBytes($prgPath)
    if ($prg.Length -lt 3) { throw 'GUI64 RAM image is missing its header or payload.' }
    $loadAddress = [int]$prg[0] + ([int]$prg[1] -shl 8)
    if ($loadAddress -ne 0x033c) { throw 'Expected the GUI64 RAM image at $033C.' }

    # The intermediate PRG is the cartridge's RAM payload, not a standalone build.
    # Read its entry from assembler labels; no KERNAL autostart vector is emitted.
    $guiLabels = @{}
    foreach ($guiLabelLine in [IO.File]::ReadAllLines((Join-Path $buildPath "$baseName.cart.labels"))) {
        if ($guiLabelLine -match '^al C:([0-9A-Fa-f]+) \.(\S+)$') {
            $guiLabels[$Matches[2]] = [Convert]::ToInt32($Matches[1], 16)
        }
    }
    foreach ($romSymbol in 'autostart','GUI64_RAMImageEnd','MD_IMAGE_START','MD_IMAGE_SIZE','MD_ENTRY','Krill_ROMStart') {
        if (-not $guiLabels.ContainsKey($romSymbol)) { throw "Missing ROM control symbol: $romSymbol" }
    }
    $entry = $guiLabels['autostart']
    $payloadSize = $guiLabels['GUI64_RAMImageEnd'] - $loadAddress
    if ($payloadSize -lt 1 -or $loadAddress + $payloadSize -gt 0x8000 -or
        $guiLabels['MD_IMAGE_START'] -ne $loadAddress -or
        $guiLabels['MD_IMAGE_SIZE'] -ne $payloadSize -or $guiLabels['MD_ENTRY'] -ne $entry -or
        $entry -lt $loadAddress -or $entry -ge $loadAddress + $payloadSize) {
        throw 'Invalid GUI64 RAM payload or cartridge startup parameters.'
    }

    # RAM and ROM share one assembler pass so all calls resolve directly.
    # Each appended bank is now its complete $8000-$9FFF image, including padding.
    $romBanks = @{}
    $nextOffset = $payloadSize
    foreach ($bank in 0,5,6,7) {
        foreach ($suffix in 'Image','Size','Start','End') {
            $romSymbol = "BANK_$($bank)_ROM$suffix"
            if (-not $guiLabels.ContainsKey($romSymbol)) { throw "Missing ROM bank symbol: $romSymbol" }
        }
        $bankOffset = $guiLabels["BANK_$($bank)_ROMImage"] - $loadAddress
        $bankSize = $guiLabels["BANK_$($bank)_ROMSize"]
        $bankStart = $guiLabels["BANK_$($bank)_ROMStart"]
        $bankEnd = $guiLabels["BANK_$($bank)_ROMEnd"]
        if ($bankOffset -ne $nextOffset -or $bankSize -ne 8192 -or
            $bankStart -ne 0x8000 -or $bankEnd -lt $bankStart -or $bankEnd -gt 0xa000 -or
            2 + $bankOffset + $bankSize -gt $prg.Length) {
            throw "Invalid complete ROM bank $bank layout."
        }
        $bankBytes = New-Object byte[] $bankSize
        [Array]::Copy($prg, 2 + $bankOffset, $bankBytes, 0, $bankSize)
        $romBanks[$bank] = $bankBytes
        [IO.File]::WriteAllBytes((Join-Path $buildPath "$baseName.bank$bank.bin"), $bankBytes)
        $nextOffset += $bankSize
    }
    if (2 + $nextOffset -ne $prg.Length) { throw 'Unexpected bytes after the complete ROM banks.' }
    $cartPrg = New-Object byte[] ($payloadSize + 2)
    $cartPrg[0] = [byte]($loadAddress -band 255)
    $cartPrg[1] = [byte]($loadAddress -shr 8)
    [Array]::Copy($prg, 2, $cartPrg, 2, $payloadSize)
    [System.IO.File]::WriteAllBytes($prgPath, $cartPrg)
    $prg = $cartPrg

    & $acme @defines "-DMD_IMAGE_START=$loadAddress" "-DMD_IMAGE_SIZE=$payloadSize" "-DMD_ENTRY=$entry" -f plain -r "build/$baseName.magicdesk.report" --vicelabels "build/$baseName.magicdesk.labels" -o $romPath 'MagicDesk.asm'
    if ($LASTEXITCODE -ne 0) { throw "Magic Desk $Design assembly failed ($LASTEXITCODE)." }

    $rom = [System.IO.File]::ReadAllBytes($romPath)
    if ($rom.Length -ne 65536) { throw "Expected 65536 ROM bytes, got $($rom.Length)." }
    foreach ($bank in 0,5,6,7) {
        $bankBytes = $romBanks[$bank]
        for ($index = 0; $index -lt 8192; $index++) {
            if ($rom[$bank * 8192 + $index] -ne $bankBytes[$index]) {
                throw "Complete ROM bank $bank differs at byte $index."
            }
        }
    }
    for ($index = 0; $index -lt $payloadSize; $index++) {
        if ($rom[8192 + $index] -ne $prg[2 + $index]) {
            throw "ROM payload differs from GUI64 PRG at byte $index."
        }
    }

    $krillBytes = [IO.File]::ReadAllBytes((Join-Path $buildPath 'krill/install-bank.bin'))
    for ($index = 0; $index -lt $krillBytes.Length; $index++) {
        if ($rom[5 * 8192 + $index] -ne $krillBytes[$index]) {
            throw "ROM Krill bank differs at byte $index."
        }
    }
    if ($guiLabels['Krill_ROMStart'] -ne 0x8000 + $krillBytes.Length) { throw 'ROM control must follow the installer.' }
    $guard = [IO.File]::ReadAllBytes((Join-Path $buildPath 'krill/guard.bin'))
    for ($index = 0; $index -lt $guard.Length; $index++) {
        if ($rom[6 * 8192 + 0x200 + $index] -ne $guard[$index]) { throw "Shared guard ROM differs at byte $index." }
    }
    $copyBank = [IO.File]::ReadAllBytes((Join-Path $buildPath 'krill/copy-bank.bin'))
    if ($copyBank.Length -ne $krillBytes.Length) { throw 'Copy installer bank size differs.' }
    for ($index = 0; $index -lt 8192; $index++) {
        $expectedCopyByte = 255
        if ($index -lt $copyBank.Length) { $expectedCopyByte = $copyBank[$index] }
        if ($rom[7 * 8192 + $index] -ne $expectedCopyByte) { throw "Copy ROM differs at byte $index." }
    }
    # Expose the four payload banks too, for inspection as individual 8 KiB files.
    foreach ($bank in 1..4) {
        $bankBytes = New-Object byte[] 8192
        [Array]::Copy($rom, $bank * 8192, $bankBytes, 0, 8192)
        [IO.File]::WriteAllBytes((Join-Path $buildPath "$baseName.bank$bank.bin"), $bankBytes)
    }
    $stream = New-Object System.IO.MemoryStream
    $writer = New-Object System.IO.BinaryWriter($stream)
    try {
        $writer.Write([System.Text.Encoding]::ASCII.GetBytes('C64 CARTRIDGE   '))
        Write-BigEndian32 $writer 64
        Write-BigEndian16 $writer 0x0100
        Write-BigEndian16 $writer 19  # Magic Desk
        $writer.Write([byte]0)        # EXROM low
        $writer.Write([byte]1)        # GAME high: 8 KiB cartridge
        $writer.Write((New-Object byte[] 6))
        $name = New-Object byte[] 32
        $nameBytes = [System.Text.Encoding]::ASCII.GetBytes("GUI64 $Design Magic Desk")
        [Array]::Copy($nameBytes, $name, $nameBytes.Length)
        $writer.Write($name)
        for ($bank = 0; $bank -lt 8; $bank++) {
            $writer.Write([System.Text.Encoding]::ASCII.GetBytes('CHIP'))
            Write-BigEndian32 $writer 0x2010
            Write-BigEndian16 $writer 0       # ROM
            Write-BigEndian16 $writer $bank
            Write-BigEndian16 $writer 0x8000
            Write-BigEndian16 $writer 0x2000
            $writer.Write($rom, $bank * 8192, 8192)
        }
        $writer.Flush()
        [System.IO.File]::WriteAllBytes($crtPath, $stream.ToArray())
    }
    finally {
        $writer.Dispose()
        $stream.Dispose()
    }
    Write-Host ('Built {0}: 64 KiB ROM, {1} bytes CRT, GUI64 ${2:X4}-${3:X4}, entry ${4:X4}.' -f $crtPath, (Get-Item -LiteralPath $crtPath).Length, $loadAddress, ($loadAddress + $payloadSize - 1), $entry)
    if ($Run) {
        & x64sc -cartcrt $crtPath
    }
}
finally {
    Pop-Location
}
