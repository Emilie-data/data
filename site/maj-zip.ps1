

$dossier = "$env:USERPROFILE\Documents\site"
$nomFichier = "donnees.zip"
$destination = Join-Path $dossier $nomFichier
$url = "https://www.data.gouv.fr/api/1/datasets/r/98f7cac6-6b29-4859-8739-51b825196959"
New-Item -ItemType Directory -Force -Path $dossier | Out-Null
Invoke-WebRequest -Uri $url -OutFile $destination -TimeoutSec 30
exit 0
