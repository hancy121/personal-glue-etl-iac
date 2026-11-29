$bytes = [System.IO.File]::ReadAllBytes($SCRIPT_FILE)

if (
    $bytes.Length -ge 3 -and
    $bytes[0] -eq 0xEF -and
    $bytes[1] -eq 0xBB -and
    $bytes[2] -eq 0xBF
) {
    [System.IO.File]::WriteAllBytes(
        $SCRIPT_FILE,
        $bytes[3..($bytes.Length - 1)]
    )
}

$R_SCRIPT_PATH = $SCRIPT_FILE.Replace('\', '/')

& $RSCRIPT -e "parse(file='$R_SCRIPT_PATH'); cat('R SYNTAX OK\n')"

if ($LASTEXITCODE -ne 0) {
    throw "R script still has a syntax or encoding problem."
}
