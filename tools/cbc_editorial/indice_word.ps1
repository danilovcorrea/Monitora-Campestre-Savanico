param([Parameter(Mandatory = $true)][string]$DocumentPath)

$ErrorActionPreference = 'Stop'
$word = $null
$doc = $null
$discard = 0

function Get-IndexFields($document) {
    foreach ($field in $document.Fields) {
        $match = [regex]::Match($field.Code.Text, '(?i)^\s*PAGEREF\s+(?:"([^"]+)"|([^\s\\]+))')
        if (!$match.Success) { continue }
        $bookmark = if ($match.Groups[1].Success) { $match.Groups[1].Value } else { $match.Groups[2].Value }
        if (!$document.Bookmarks.Exists($bookmark)) { throw "Missing bookmark: $bookmark" }
        $range = $document.Bookmarks.Item($bookmark).Range.Duplicate
        $range.Collapse(1)
        $page = [int]$range.Information(1)
        if ($page -lt 1) { throw "Page unavailable: $bookmark" }
        [pscustomobject]@{ Field = $field; Bookmark = $bookmark; Page = $page; Cached = $field.Result.Text.Trim() }
    }
}

try {
    $word = New-Object -ComObject Word.Application
    $word.Visible = $false
    $word.DisplayAlerts = 0
    $doc = $word.Documents.Open($DocumentPath, $false, $false, $false)
    $expected = @()
    for ($attempt = 0; $attempt -lt 3; $attempt++) {
        $doc.Repaginate()
        $fields = @(Get-IndexFields $doc)
        if (!$fields.Count) { throw 'No PAGEREF index fields' }
        foreach ($entry in $fields) {
            if ($entry.Cached -ne [string]$entry.Page) { $entry.Field.Result.Text = [string]$entry.Page }
        }
        $doc.Repaginate()
        $expected = @(Get-IndexFields $doc)
        if (!@($expected | Where-Object { $_.Cached -ne [string]$_.Page }).Count) { break }
    }
    if (@($expected | Where-Object { $_.Cached -ne [string]$_.Page }).Count) {
        throw 'The index did not converge after repagination'
    }
    $doc.Save()
    $doc.Close([ref]$discard)
    $doc = $null
    $doc = $word.Documents.Open($DocumentPath, $false, $true, $false)
    $doc.Repaginate()
    $observed = @(Get-IndexFields $doc)
    if ($observed.Count -ne $expected.Count -or
        @($observed | Where-Object { $_.Cached -ne [string]$_.Page }).Count) {
        throw 'The saved index is inconsistent after reopening'
    }
    Write-Output "MONITORA_INDICE_WORD_OK $($observed.Count)"
} catch {
    Write-Output $_.Exception.Message
    exit 2
} finally {
    if ($null -ne $doc) { $doc.Close([ref]$discard) }
    if ($null -ne $word) {
        $word.Quit([ref]$discard)
        [void][System.Runtime.InteropServices.Marshal]::ReleaseComObject($word)
    }
}
