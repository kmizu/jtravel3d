# Station and facility announcements. Render locally without changing mixer settings.
Add-Type -AssemblyName System.Speech
$voice = New-Object System.Speech.Synthesis.SpeechSynthesizer
try {
    $voice.SelectVoice("Microsoft Haruka Desktop")
    $voice.Rate=2
    $lines=@("つくばエクスプレス、全線、運転見合わせ。","第四学群、地上展開を開始します。","全研究機関は、所定の位置まで退避してください。","ちくれい、よんごう。発進。","新線、開通。","しゅゼンマイ、規定の三回転まで巻き上げます。")
    for($i=0;$i -lt $lines.Count;$i++){
        $voice.SetOutputToWaveFile("$PSScriptRoot/../reports/PA$i.wav")
        $voice.Speak($lines[$i])
        $voice.SetOutputToNull()
    }
} finally { $voice.Dispose() }
