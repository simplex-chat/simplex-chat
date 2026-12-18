param(
  [Parameter(Mandatory = $true)] [string] $App,
  [Parameter(Mandatory = $true)] [string] $Out
)

$ErrorActionPreference = "Continue"
New-Item -ItemType Directory -Force $Out | Out-Null
$Out = (Resolve-Path $Out).Path
$App = (Resolve-Path $App).Path
$checks = Join-Path $Out "checks.txt"
Set-Content $checks "" -Encoding utf8
$dataDir = Join-Path $env:APPDATA "SimpleX"
$settings = Join-Path $dataDir "settings.properties"
$preeditKana = -join (0x306B, 0x307B, 0x3093, 0x3054 | ForEach-Object { "{0}u{1:x4}" -f [char]92, $_ })
$committedKanji = -join (0x65E5, 0x672C, 0x8A9E | ForEach-Object { "{0}u{1:x4}" -f [char]92, $_ })
$script:shotIndex = 0
$script:scale = 1
$script:mode = "main"

Add-Type -AssemblyName System.Drawing, System.Windows.Forms, UIAutomationClient, UIAutomationTypes
Add-Type -ReferencedAssemblies System.Drawing -TypeDefinition @"
using System;
using System.Drawing;
using System.Runtime.InteropServices;
using System.Text;

public static class Win {
  [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
  public delegate bool EnumProc(IntPtr hwnd, IntPtr lParam);
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern IntPtr FindWindow(string cls, string title);
  [StructLayout(LayoutKind.Sequential)] public struct POINT { public int X, Y; }
  [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
  [DllImport("user32.dll")] public static extern bool GetClientRect(IntPtr h, out RECT r);
  [DllImport("user32.dll")] public static extern bool ClientToScreen(IntPtr h, ref POINT p);
  [DllImport("user32.dll")] public static extern bool MoveWindow(IntPtr h, int x, int y, int w, int hh, bool repaint);
  [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);
  [DllImport("user32.dll")] public static extern bool SetCursorPos(int x, int y);
  [DllImport("user32.dll")] public static extern void mouse_event(uint flags, int dx, int dy, int data, UIntPtr extra);
  [DllImport("user32.dll")] public static extern void keybd_event(byte vk, byte scan, uint flags, UIntPtr extra);
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern int GetClassName(IntPtr h, StringBuilder sb, int n);
  [DllImport("user32.dll", CharSet = CharSet.Unicode)] public static extern int GetWindowText(IntPtr h, StringBuilder sb, int n);
  [DllImport("user32.dll")] public static extern bool EnumChildWindows(IntPtr h, EnumProc cb, IntPtr l);
  [DllImport("user32.dll")] public static extern IntPtr GetParent(IntPtr h);
  [DllImport("user32.dll")] public static extern uint GetWindowThreadProcessId(IntPtr h, out uint pid);
  [DllImport("user32.dll")] public static extern bool IsWindowVisible(IntPtr h);
  [DllImport("user32.dll")] public static extern bool ShowWindow(IntPtr h, int cmd);
  [DllImport("user32.dll")] public static extern bool PostMessage(IntPtr h, uint msg, IntPtr w, IntPtr l);
  [DllImport("user32.dll")] public static extern IntPtr SendMessage(IntPtr h, uint msg, IntPtr w, IntPtr l);
  [DllImport("user32.dll")] public static extern IntPtr GetFocus();
  [DllImport("imm32.dll")] public static extern IntPtr ImmGetDefaultIMEWnd(IntPtr h);
  [DllImport("kernel32.dll")] public static extern IntPtr OpenThread(uint access, bool inherit, uint id);
  [DllImport("kernel32.dll")] public static extern uint SuspendThread(IntPtr h);
  [DllImport("kernel32.dll")] public static extern uint ResumeThread(IntPtr h);
  [DllImport("kernel32.dll")] public static extern bool CloseHandle(IntPtr h);
  [StructLayout(LayoutKind.Sequential)] public struct GUITHREADINFO {
    public int cbSize; public int flags;
    public IntPtr hwndActive, hwndFocus, hwndCapture, hwndMenuOwner, hwndMoveSize, hwndCaret;
    public RECT rcCaret;
  }
  [DllImport("user32.dll")] public static extern bool GetGUIThreadInfo(uint tid, ref GUITHREADINFO info);

  public static string ClassOf(IntPtr h) { var sb = new StringBuilder(256); GetClassName(h, sb, 256); return sb.ToString(); }
  public static string TextOf(IntPtr h) { var sb = new StringBuilder(256); GetWindowText(h, sb, 256); return sb.ToString(); }

  public static IntPtr Child(IntPtr parent, string cls, string text) {
    IntPtr found = IntPtr.Zero;
    EnumChildWindows(parent, (c, l) => {
      if (found == IntPtr.Zero && ClassOf(c).StartsWith(cls) && (text == null || TextOf(c) == text) && IsWindowVisible(c)) found = c;
      return true;
    }, IntPtr.Zero);
    return found;
  }

  public static string Rect(IntPtr h) {
    RECT r;
    GetWindowRect(h, out r);
    return string.Format("{0} {1} {2} {3}", r.Left, r.Top, r.Right - r.Left, r.Bottom - r.Top);
  }

  public static string VisibleRect(IntPtr h, IntPtr frame) {
    RECT r, c;
    GetWindowRect(h, out r);
    GetClientRect(frame, out c);
    var p = new POINT();
    ClientToScreen(frame, ref p);
    int left = Math.Max(r.Left, p.X), top = Math.Max(r.Top, p.Y);
    int right = Math.Min(r.Right, p.X + c.Right), bottom = Math.Min(r.Bottom, p.Y + c.Bottom);
    return string.Format("{0} {1} {2} {3}", left, top, right - left, bottom - top);
  }

  public static string Tree(IntPtr root) {
    var sb = new StringBuilder();
    Walk(root, 0, sb);
    return sb.ToString();
  }

  static void Walk(IntPtr h, int depth, StringBuilder sb) {
    uint pid;
    uint tid = GetWindowThreadProcessId(h, out pid);
    sb.AppendFormat("{0}{1:X} class={2} text=\"{3}\" rect={4} visible={5} thread={6}\n",
      new string(' ', depth * 2), h.ToInt64(), ClassOf(h), TextOf(h), Rect(h), IsWindowVisible(h), tid);
    EnumChildWindows(h, (c, l) => { if (GetParent(c) == h) Walk(c, depth + 1, sb); return true; }, IntPtr.Zero);
  }

  public static IntPtr FocusHwnd() {
    var info = new GUITHREADINFO();
    info.cbSize = Marshal.SizeOf(info);
    return GetGUIThreadInfo(0, ref info) ? info.hwndFocus : IntPtr.Zero;
  }

  public static string Bounds(Bitmap bmp, Color colour) {
    int left = int.MaxValue, top = int.MaxValue, right = -1, bottom = -1;
    for (int y = 0; y < bmp.Height; y++) {
      for (int x = 0; x < bmp.Width; x++) {
        Color c = bmp.GetPixel(x, y);
        if (Math.Abs(c.R - colour.R) < 16 && Math.Abs(c.G - colour.G) < 16 && Math.Abs(c.B - colour.B) < 16) {
          if (x < left) left = x;
          if (y < top) top = y;
          if (x > right) right = x;
          if (y > bottom) bottom = y;
        }
      }
    }
    return right < 0 ? "none" : string.Format("{0} {1} {2} {3}", left, top, right - left + 1, bottom - top + 1);
  }
}
"@

function Log($line) {
  $text = "{0} {1}" -f (Get-Date -Format "HH:mm:ss"), $line
  Write-Host $text
  Add-Content (Join-Path $Out "steps.log") $text -Encoding utf8
}

function Check($what, [scriptblock] $test) {
  $result = if (& $test) { "PASS $($script:mode): $what" } else { "FAIL $($script:mode): $what" }
  Write-Host $result
  Add-Content $checks $result -Encoding utf8
}

function Screen {
  $bounds = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds
  $bmp = New-Object System.Drawing.Bitmap $bounds.Width, $bounds.Height
  $g = [System.Drawing.Graphics]::FromImage($bmp)
  $g.CopyFromScreen($bounds.Location, [System.Drawing.Point]::Empty, $bounds.Size)
  $g.Dispose()
  $bmp
}

function Shot($name) {
  $script:shotIndex++
  $file = Join-Path $Out ("{0:D2}-{1}-{2}.png" -f $script:shotIndex, $script:mode, $name)
  $bmp = Screen
  $bmp.Save($file, [System.Drawing.Imaging.ImageFormat]::Png)
  $bmp.Dispose()
  Log "shot $(Split-Path $file -Leaf)"
}

function ColourRect($colour) {
  $bmp = Screen
  $rect = [Win]::Bounds($bmp, $colour)
  $bmp.Dispose()
  $rect
}

function Click($x, $y, [switch] $Right) {
  [void][Win]::SetCursorPos($x, $y)
  Start-Sleep -Milliseconds 150
  $down, $up = if ($Right) { 0x8, 0x10 } else { 0x2, 0x4 }
  [Win]::mouse_event($down, 0, 0, 0, [UIntPtr]::Zero)
  [Win]::mouse_event($up, 0, 0, 0, [UIntPtr]::Zero)
  Start-Sleep 1
  Log "click $x,$y"
}

function Keys($keys) {
  [System.Windows.Forms.SendKeys]::SendWait($keys)
  Start-Sleep 1
  Log "keys $keys"
}

function Wheel($delta, $count) {
  for ($i = 0; $i -lt $count; $i++) {
    [Win]::mouse_event(0x800, 0, 0, $delta, [UIntPtr]::Zero)
    Start-Sleep -Milliseconds 120
  }
  Start-Sleep 1
  Log "wheel $delta x $count"
}

function AppLog {
  try {
    $stream = [System.IO.File]::Open($script:stderr, [System.IO.FileMode]::Open, [System.IO.FileAccess]::Read, [System.IO.FileShare]::ReadWrite)
    $reader = New-Object System.IO.StreamReader($stream)
    $text = $reader.ReadToEnd()
    $reader.Close()
    $text
  } catch { "" }
}

function QtState {
  $states = [regex]::Matches((AppLog), 'state [0-9]+ focusWindow=[^\r\n]*')
  if ($states.Count -gt 0) { $states[$states.Count - 1].Value } else { "" }
}

function StateShows($text) {
  for ($i = 0; $i -lt 20; $i++) {
    if ((QtState).Contains($text)) { return $true }
    Start-Sleep -Milliseconds 250
  }
  Log "state: $(QtState); expected $text"
  return $false
}

function StateValue($name) {
  $m = [regex]::Match((QtState), "$name=([^ ]+)")
  if ($m.Success) { $m.Groups[1].Value } else { $null }
}

function View { [Win]::Child($script:hwnd, "Qt", "Chats") }

function Canvas { [Win]::GetParent((View)) }

function ViewShown {
  for ($i = 0; $i -lt 40; $i++) {
    if ((View) -ne [IntPtr]::Zero) { return $true }
    Start-Sleep -Milliseconds 250
  }
  return $false
}

function ViewRemoved {
  for ($i = 0; $i -lt 40; $i++) {
    if ((View) -eq [IntPtr]::Zero) { return $true }
    Start-Sleep -Milliseconds 250
  }
  return $false
}

function Layout {
  $rect = [Win]::Rect((Canvas)).Split(" ") | ForEach-Object { [int]$_ }
  $s = $script:scale
  $script:canvasRect = [Win]::Rect((Canvas))
  $script:canvasX = $rect[0]
  $script:canvasY = $rect[1]
  $script:canvasW = $rect[2]
  $script:canvasH = $rect[3]
  $script:fieldX = $rect[0] + [int]($rect[2] / 2)
  $script:qtFieldY = $rect[1] + $rect[3] - 30 * $s
  $script:toolbarY = $rect[1] + $rect[3] + 28 * $s
  $script:profileX = $rect[0] + 27 * $s
  $script:newChatX = $rect[0] + 363 * $s
  $script:composeX = $rect[0] + 300 * $s
  $script:centerX = $rect[0] + $rect[2] + 300 * $s
  $script:centerY = $rect[1] + 300 * $s
  Log "canvas $($script:canvasRect)"
}

function RowY($index) { $script:canvasY + (31 + 32 + 64 * $index) * $script:scale }

function GeometryEqualsCanvas {
  $canvas = [Win]::Rect((Canvas))
  $view = [Win]::Rect((View))
  $visible = [Win]::VisibleRect((Canvas), $script:hwnd)
  $magenta = ColourRect ([System.Drawing.Color]::Magenta)
  $size = $canvas.Split(" ")
  $qt = StateShows ("geometry=0,0 {0}x{1}" -f ([int]$size[2] / $script:scale), ([int]$size[3] / $script:scale))
  $unset = [regex]::Matches((AppLog), 'Unable to set geometry').Count
  Log "geometry: canvas $canvas, view $view, canvas in the window's client area $visible, magenta border $magenta, Qt's $([regex]::Match((QtState), 'geometry=[^ ]+ [^ ]+').Value), geometries Qt could not set $unset"
  ($canvas -eq $view) -and ($visible -eq $magenta) -and $qt -and ($unset -eq 0)
}

function Setting($name, $value) {
  $lines = @(Get-Content $settings -Encoding utf8 | Where-Object { -not $_.StartsWith("$name=") })
  $lines += "$name=$value"
  [System.IO.File]::WriteAllLines($settings, [string[]]$lines)
}

function FullSize {
  $area = [System.Windows.Forms.Screen]::PrimaryScreen.WorkingArea
  [void][Win]::MoveWindow($script:hwnd, $area.X, $area.Y, [Math]::Min(1366, $area.Width), [Math]::Min(768, $area.Height), $true)
}

function StartApp($javaOptions, $qtScale) {
  $env:QT_FORCE_STDERR_LOGGING = "1"
  if ($script:mode -in "default-renderer", "renderer-failure") { Remove-Item Env:QT_QUICK_BACKEND -ErrorAction SilentlyContinue } else { $env:QT_QUICK_BACKEND = "software" }
  if ($qtScale) { $env:QT_SCALE_FACTOR = $qtScale } else { Remove-Item Env:QT_SCALE_FACTOR -ErrorAction SilentlyContinue }
  $env:JAVA_TOOL_OPTIONS = $javaOptions
  $script:stderr = Join-Path $Out "app-$($script:mode)-stderr.log"
  Log "start $($script:mode): JVM options '$javaOptions', QT_SCALE_FACTOR $qtScale"
  $script:launcher = Start-Process -FilePath (Join-Path $App "SimpleX.exe") -PassThru `
    -RedirectStandardOutput (Join-Path $Out "app-$($script:mode)-stdout.log") -RedirectStandardError $script:stderr
  $script:hwnd = [IntPtr]::Zero
  for ($i = 0; $i -lt 360; $i++) {
    $h = [Win]::FindWindow("SunAwtFrame", "SimpleX")
    if ($h -ne [IntPtr]::Zero -and [Win]::IsWindowVisible($h)) { $script:hwnd = $h; break }
    Start-Sleep -Milliseconds 500
  }
  if ($script:hwnd -eq [IntPtr]::Zero) {
    Log "error: no app window"
    return $false
  }
  [uint32]$owner = 0
  $script:awtThread = [Win]::GetWindowThreadProcessId($script:hwnd, [ref]$owner)
  $script:proc = Get-Process -Id $owner
  $null = $script:proc.Handle
  FullSize
  [void][Win]::SetForegroundWindow($script:hwnd)
  if ($script:mode -eq "renderer-failure") { return $true }
  for ($i = 0; $i -lt 120; $i++) {
    if ((QtState) -and ((View) -ne [IntPtr]::Zero)) { break }
    Start-Sleep -Milliseconds 500
  }
  Start-Sleep 3
  Check "the view starts and shows inside the app window" { (View) -ne [IntPtr]::Zero }
  [Win]::Tree($script:hwnd) | Set-Content (Join-Path $Out "hwnd-tree-$($script:mode).txt") -Encoding utf8
  if ((View) -eq [IntPtr]::Zero) { return $false }
  Layout
  return $true
}

function StopApp {
  Stop-Process -Id $script:proc.Id -Force -ErrorAction SilentlyContinue
  Stop-Process -Id $script:launcher.Id -Force -ErrorAction SilentlyContinue
  Start-Sleep 3
  Log "app stopped"
}

function SecondLaunch([string[]] $arguments) {
  $exe = Join-Path $App "SimpleX.exe"
  $p = if ($arguments) { Start-Process -FilePath $exe -ArgumentList $arguments -PassThru } else { Start-Process -FilePath $exe -PassThru }
  [void]$p.WaitForExit(60000)
  Log "second launch $arguments exited"
}

function UiaFocus {
  try {
    $c = [System.Windows.Automation.AutomationElement]::FocusedElement.Current
    "{0} `"{1}`"" -f $c.ControlType.ProgrammaticName, $c.Name
  } catch { "error $_" }
}

function DumpUia {
  $lines = New-Object System.Collections.Generic.List[string]
  $walker = [System.Windows.Automation.TreeWalker]::RawViewWalker
  function Walk($e, $depth) {
    try {
      $c = $e.Current
      $lines.Add(("  " * $depth) + ("{0} `"{1}`" class={2}" -f $c.ControlType.ProgrammaticName, $c.Name, $c.ClassName))
    } catch {
      return
    }
    if ($depth -gt 14) { return }
    $child = $walker.GetFirstChild($e)
    while ($child) {
      Walk $child ($depth + 1)
      $child = $walker.GetNextSibling($child)
    }
  }
  Walk ([System.Windows.Automation.AutomationElement]::FromHandle($script:hwnd)) 0
  $file = Join-Path $Out "uia-$($script:mode).txt"
  $lines | Set-Content $file -Encoding utf8
  $file
}

function Show {
  Shot "view-shown"
  Check "the view's geometry equals the canvas's, and its border is drawn at the canvas's edges" { GeometryEqualsCanvas }
  $uia = DumpUia
  Check "UI Automation lists the view's rows with names under the app window" { (Get-Content $uia -Encoding utf8) -match 'ListItem "Alice Wong, See you at ten tomorrow, 10:42"' }
}

function FocusAndTyping {
  Click $script:composeX $script:toolbarY
  Keys "{TAB}"
  Check "Tab from Compose focuses the view's first row" { StateShows "focusItem=row:Alice Wong" }
  Check "the view's window is Qt's focus window after Tab" { StateShows "focusWindow=view" }
  Keys "{DOWN}{DOWN}"
  Check "Down Down moves the view's list to the third row" { StateShows "currentIndex=2" }
  Check "UI Automation reports the third row focused" { (UiaFocus).Contains("Carol Diaz") }
  Keys "{TAB}"
  Check "Tab moves to the view's text field" { StateShows "focusItem=field" }
  Keys "hello qt"
  Check "typing reaches the view's text field" { StateShows 'field="hello qt"' }
  Shot "field-typed"
  Keys "{TAB}"
  Check "Tab from the view's text field leaves the view" { StateShows "focusWindow=none" }
  Keys "x"
  Check "keys after Tab out do not reach the view" { (QtState).Contains('field="hello qt"') }
  Keys "+{TAB}"
  Check "Shift+Tab from Compose returns to the view's text field" { StateShows "focusItem=field" }
  Keys "+{TAB}"
  Check "Shift+Tab moves to the view's list" { StateShows "focusItem=row:Carol Diaz" }
  Click $script:fieldX (RowY 4)
  Check "a click on the fifth row selects it" { StateShows "currentIndex=4" }
  Check "the view is focused after the click" { StateShows "focusWindow=view" }
  Click $script:fieldX $script:qtFieldY
  Keys " click"
  Check "a click on the view's field and typing reach it" { StateShows 'field="hello qt click"' }
  Click $script:composeX $script:toolbarY
  Check "the view is not focused after a click on Compose" { StateShows "focusWindow=none" }
  Keys "z"
  Check "keys after a click on Compose do not reach the view" { (QtState).Contains('field="hello qt click"') }
  Click $script:fieldX (RowY 1)
  Click $script:fieldX (RowY 3)
  Click $script:fieldX $script:qtFieldY
  Keys "^a{BACKSPACE}three"
  Check "after three clicks into the view, typing reaches its field" { StateShows 'field="three"' }
}

function WheelChecks {
  Click $script:composeX $script:toolbarY
  [void][Win]::SetCursorPos($script:fieldX, (RowY 2))
  Start-Sleep 1
  $before = StateValue "contentY"
  Wheel -120 5
  $after = StateValue "contentY"
  Log "wheel: contentY $before -> $after"
  Check "the wheel over the view scrolls its list" { [double]$after -gt [double]$before }
  Check "the wheel over the view leaves the keyboard focus in Compose" { (QtState).Contains("focusWindow=none") }
  Wheel 120 5
  $before = StateValue "contentY"
  Wheel -30 8
  $after = StateValue "contentY"
  Check "quarter-notch wheel deltas, as from a touchpad, scroll the view's list" { [double]$after -gt [double]$before }
  Wheel 120 5
}

function FieldFocused {
  Click $script:fieldX $script:qtFieldY
  Keys "^a{BACKSPACE}"
}

function InputMethod {
  try {
    $list = Get-WinUserLanguageList
    $list.Add("ja-JP")
    Set-WinUserLanguageList $list -Force
  } catch { Log "adding ja-JP failed: $_" }
  FieldFocused
  [Win]::keybd_event(0xA4, 0, 0, [UIntPtr]::Zero)
  [Win]::keybd_event(0xA0, 0, 0, [UIntPtr]::Zero)
  [Win]::keybd_event(0xA0, 0, 2, [UIntPtr]::Zero)
  [Win]::keybd_event(0xA4, 0, 2, [UIntPtr]::Zero)
  Start-Sleep 2
  $focus = [Win]::FocusHwnd()
  $ime = [Win]::ImmGetDefaultIMEWnd($focus)
  [void][Win]::SendMessage($ime, 0x0283, [IntPtr]6, [IntPtr]1)
  Start-Sleep 1
  $first = [Diagnostics.Stopwatch]::StartNew()
  Keys "a"
  $firstKana = "{0}u3042" -f [char]92
  while ($first.ElapsedMilliseconds -lt 30000 -and -not (QtState).Contains("preedit=`"$firstKana`"")) { Start-Sleep -Milliseconds 250 }
  Log "the IME of $([Win]::ClassOf($focus)) showed its first preedit in the view after $($first.ElapsedMilliseconds) ms"
  Keys "{ENTER}"
  Keys "^a{BACKSPACE}"
  Start-Sleep 1
  Keys "nihongo"
  Shot "ime-composing"
  Check "the Windows IME composes in the view's field: preedit exactly the kana, the field still empty" { StateShows "field=`"`" preedit=`"$preeditKana`"" }
  Keys " "
  Keys "{ENTER}"
  Shot "ime-committed"
  Check "the Windows IME commits exactly the kanji into the view's field" { StateShows "field=`"$committedKanji`" preedit=`"`"" }
  [Win]::keybd_event(0xA4, 0, 0, [UIntPtr]::Zero)
  [Win]::keybd_event(0xA0, 0, 0, [UIntPtr]::Zero)
  [Win]::keybd_event(0xA0, 0, 2, [UIntPtr]::Zero)
  [Win]::keybd_event(0xA4, 0, 2, [UIntPtr]::Zero)
  Start-Sleep 1
}

function ClipboardChecks {
  FieldFocused
  Keys "clip-from-qt"
  Keys "^a^c"
  Check "text copied in the view's field is on the Windows clipboard" { (Get-Clipboard) -ceq "clip-from-qt" }
  Set-Clipboard "clip-from-windows"
  FieldFocused
  Keys "^v"
  Check "text on the Windows clipboard pastes into the view's field" { StateShows 'field="clip-from-windows"' }
}

function SmbConnections {
  @(Get-NetTCPConnection -RemotePort 445, 139 -ErrorAction SilentlyContinue | Where-Object { $_.State -ne "Listen" }).Count
}

function HostileRows {
  Click $script:fieldX (RowY 0)
  $focusAtMallory = ""
  for ($i = 0; $i -lt 14; $i++) {
    [System.Windows.Forms.SendKeys]::SendWait("{DOWN}")
    Start-Sleep -Milliseconds 300
    if ($i -eq 11) { $focusAtMallory = UiaFocus }
  }
  Start-Sleep 3
  Shot "hostile-rows"
  $smb = SmbConnections
  Log "SMB connections: $($script:smbBefore) before the app, $smb after the hostile rows; UIA focus at row 12: $focusAtMallory"
  Check "a listener runs on the hostile row's address" { @(Get-NetTCPConnection -LocalPort 8765 -State Listen -ErrorAction SilentlyContinue).Count -gt 0 }
  Check "no connection reached the listener of the hostile row's URLs" { -not (Test-Path $listenerLog) -or @(Get-Content $listenerLog).Count -eq 0 }
  Check "no SMB connection follows the file URL with a host" { $smb -le $script:smbBefore }
  $log = AppLog
  Check "the view refused the hostile http URL" { $log.Contains("sxqt: url refused: http://127.0.0.1:8765/avatar.png") }
  Check "the view refused the file URL with a host" { $log.Contains("sxqt: url refused: file://127.0.0.1/share/avatar.png") }
  Check "the view refused the hostless file URL of a UNC path" { $log -match 'sxqt: url refused: file:.*127\.0\.0\.1/share/x\.png' }
  Check "the hostile name reaches UI Automation as literal text" { $focusAtMallory.Contains('Mallory <img src=') }
  for ($i = 0; $i -lt 14; $i++) { [System.Windows.Forms.SendKeys]::SendWait("{UP}") }
  Start-Sleep 1
}

function KeyPath {
  Click $script:composeX $script:toolbarY
  FieldFocused
  $thread = [Win]::OpenThread(0x0002, $false, $script:awtThread)
  [void][Win]::SuspendThread($thread)
  Log "app window thread $($script:awtThread) suspended"
  [void][Win]::SetCursorPos($script:fieldX, $script:qtFieldY)
  [Win]::mouse_event(0x2, 0, 0, 0, [UIntPtr]::Zero)
  [Win]::mouse_event(0x4, 0, 0, 0, [UIntPtr]::Zero)
  Start-Sleep -Milliseconds 200
  [System.Windows.Forms.SendKeys]::SendWait("xyz")
  Start-Sleep 2
  [void][Win]::ResumeThread($thread)
  [void][Win]::CloseHandle($thread)
  Log "app window thread resumed"
  Start-Sleep 3
  Check "with the view focused, keys typed after a click into its field while the app window's thread is suspended reach it" { StateShows 'field="xyz"' }
}

function LastFrameTop($canvas) {
  $c = $canvas.Split(" ")
  $m = (ColourRect ([System.Drawing.Color]::Magenta)).Split(" ")
  Log "last frame's border $($m -join ' '), canvas before the overlay $canvas"
  ($m[0] -eq $c[0]) -and ($m[1] -eq $c[1]) -and ($m[2] -eq $c[2])
}

function Overlay($name, $openX, $openY, $closeX, $closeY) {
  [void][Win]::SetCursorPos($script:fieldX, (RowY 2))
  Wheel -120 3
  $before = StateValue "contentY"
  $canvas = $script:canvasRect
  Click $openX $openY
  Check "${name}: the view's window is removed while it covers the column" { ViewRemoved }
  if ($name -eq "user picker") {
    Check "${name}: the column shows the view's last frame above the picker" { LastFrameTop $canvas }
  }
  Shot "overlay-$name"
  Click $closeX $closeY
  Check "${name}: the view's window is back after it closes" { ViewShown }
  Start-Sleep 2
  $after = StateValue "contentY"
  Check "${name}: the view keeps its scroll position ($before)" { $before -and $after -and ([double]$before -gt 0) -and ([Math]::Abs([double]$before - [double]$after) -lt 1) }
  Check "${name}: the view's geometry equals the canvas's after it closes" { GeometryEqualsCanvas }
  Layout
  [void][Win]::SetCursorPos($script:fieldX, (RowY 2))
  Wheel 120 3
}

function DialogKeepsFocus {
  FieldFocused
  Keys "a"
  SecondLaunch @("simplexchat:/qt-host/test")
  Check "dialog: the view's window is removed while the alert covers the column" { ViewRemoved }
  Shot "overlay-dialog"
  Click ($script:canvasX + $script:canvasW + 50 * $script:scale) ($script:canvasY + 50 * $script:scale)
  Check "dialog: the view's window is back after the alert closes" { ViewShown }
  Start-Sleep 1
  Keys "b"
  Check "dialog: the view, focused before the alert, takes the keys after it closes" { StateShows 'field="ab"' }
  Check "dialog: the view's geometry equals the canvas's after the alert closes" { GeometryEqualsCanvas }
  Layout
}

function ImageSent {
  for ($i = 0; $i -lt 40; $i++) {
    $r = (ColourRect ([System.Drawing.Color]::Lime)).Split(" ")
    if ($r[0] -ne "none" -and [int]$r[2] -ge 100 -and [int]$r[3] -ge 100) {
      $script:imageX = [int]$r[0] + [int]([int]$r[2] / 2)
      $script:imageY = [int]$r[1] + [int]([int]$r[3] / 2)
      return $true
    }
    Start-Sleep -Milliseconds 500
  }
  return $false
}

function ImageOverColumn {
  for ($i = 0; $i -lt 20; $i++) {
    $r = (ColourRect ([System.Drawing.Color]::Lime)).Split(" ")
    if ($r[0] -ne "none" -and [int]$r[2] -ge 100 -and [int]$r[0] -lt $script:canvasX + $script:canvasW) { return $true }
    Start-Sleep -Milliseconds 500
  }
  return $false
}

function GroupWithImage {
  $s = $script:scale
  $image = Join-Path $Out "image.png"
  $bmp = New-Object System.Drawing.Bitmap 480, 240
  $g = [System.Drawing.Graphics]::FromImage($bmp)
  $g.Clear([System.Drawing.Color]::Lime)
  $g.Dispose()
  $bmp.Save($image, [System.Drawing.Imaging.ImageFormat]::Png)
  $bmp.Dispose()
  Click $script:newChatX $script:toolbarY
  Start-Sleep 2
  Click ($script:canvasX + 111 * $s) ($script:canvasY + $script:canvasH - 215 * $s)
  Start-Sleep 2
  Click $script:fieldX ($script:canvasY + 300 * $s)
  Keys "overlays"
  Click ($script:canvasX + 111 * $s) ($script:canvasY + 361 * $s)
  Check "group: the view's window is back after a group is created" { ViewShown }
  Click $script:composeX $script:toolbarY
  Keys "{ESC}"
  FullSize
  Start-Sleep 2
  Layout
  Set-Clipboard -Value $image
  Click $script:centerX ($script:toolbarY - 57 * $s)
  Keys "^v"
  Start-Sleep 2
  Keys "{ENTER}"
  Check "group: an image sent in the group is drawn in its chat" { ImageSent }
  Shot "group-image"
}

function ChatOverlays {
  GroupWithImage
  if (-not $script:imageX) { return }
  $canvas = $script:canvasRect
  Click $script:imageX $script:imageY -Right
  Check "menu: the view's window is removed while the menu is shown" { ViewRemoved }
  Check "menu: the column shows the view's last frame" { LastFrameTop $canvas }
  Shot "overlay-menu"
  Keys "{ESC}"
  Check "menu: the view's window is back after the menu closes" { ViewShown }
  Start-Sleep 2
  Check "menu: the view's geometry equals the canvas's after the menu closes" { GeometryEqualsCanvas }
  Click $script:imageX $script:imageY
  Check "full-screen view: the image is drawn over the chat list column" { ImageOverColumn }
  Check "full-screen view: the view's window is removed while it is shown" { ViewRemoved }
  Shot "overlay-full-screen"
  Keys "{ESC}"
  Check "full-screen view: the view's window is back after it closes" { ViewShown }
  Start-Sleep 2
  Check "full-screen view: the view's geometry equals the canvas's after it closes" { GeometryEqualsCanvas }
}

function ResizeAndMove {
  [void][Win]::MoveWindow($script:hwnd, 0, 0, 900, 600, $true)
  Start-Sleep 3
  Layout
  Shot "resized"
  Check "after a resize, the view's geometry equals the canvas's" { GeometryEqualsCanvas }
  [void][Win]::MoveWindow($script:hwnd, 60, 40, 900, 600, $true)
  Start-Sleep 3
  Layout
  Shot "moved"
  Check "after a move, the view's geometry equals the canvas's" { GeometryEqualsCanvas }
  FullSize
  Start-Sleep 3
  Layout
}

function MinimiseRestore {
  [void][Win]::ShowWindow($script:hwnd, 6)
  Start-Sleep 2
  [void][Win]::ShowWindow($script:hwnd, 9)
  [void][Win]::SetForegroundWindow($script:hwnd)
  Start-Sleep 3
  Layout
  Shot "restored"
  Check "the view is drawn after the window is minimised and restored" { GeometryEqualsCanvas }
}

function ExitApp {
  $closed = Get-Date
  [void][Win]::PostMessage($script:hwnd, 0x0010, [IntPtr]::Zero, [IntPtr]::Zero)
  if ($script:proc.WaitForExit(20000)) {
    Log "the app exited with code $($script:proc.ExitCode) $([int]((Get-Date) - $closed).TotalMilliseconds) ms after the window was closed"
    Check "the app exits with code 0 after closing its window" { $script:proc.ExitCode -eq 0 }
  } else {
    Check "the app exits within 20 s of closing its window" { $false }
    StopApp
  }
}

function Tray {
  [void][Win]::PostMessage($script:hwnd, 0x0010, [IntPtr]::Zero, [IntPtr]::Zero)
  Start-Sleep 3
  Check "closing the window with hide to tray hides it" { -not [Win]::IsWindowVisible($script:hwnd) }
  SecondLaunch @()
  Start-Sleep 3
  Check "the window shows again when the app is launched again, as from the tray" { [Win]::IsWindowVisible($script:hwnd) }
  Check "the view is shown after the window returns from the tray" { ViewShown }
  Shot "from-tray"
}

$listenerLog = Join-Path $Out "listener.log"
$listenerJob = Start-Job -ArgumentList $listenerLog -ScriptBlock {
  param($log)
  $listener = [System.Net.Sockets.TcpListener]::new([System.Net.IPAddress]::Loopback, 8765)
  $listener.Start()
  while ($true) {
    $client = $listener.AcceptTcpClient()
    Add-Content $log ("connection at " + (Get-Date -Format o)) -Encoding utf8
    $client.Close()
  }
}
Start-Sleep 3
$script:smbBefore = SmbConnections

python (Join-Path $PSScriptRoot "create-profile.py") (Join-Path $App "app\resources") $dataDir $dataDir *>&1 | Tee-Object (Join-Path $Out "create-profile.log")
Setting "DesktopCloseBehavior" "Quit"

if (StartApp "" $null) {
  Show
  FocusAndTyping
  WheelChecks
  InputMethod
  ClipboardChecks
  HostileRows
  KeyPath
  Overlay "user picker" $script:profileX $script:toolbarY $script:centerX $script:centerY
  Overlay "new chat" $script:newChatX $script:toolbarY $script:profileX $script:toolbarY
  DialogKeepsFocus
  ChatOverlays
  ResizeAndMove
  MinimiseRestore
  ExitApp
}

$script:mode = "tray"
Setting "DesktopCloseBehavior" "MinimizeToTray"
if (StartApp "" $null) {
  Tray
  StopApp
}
Setting "DesktopCloseBehavior" "Quit"

$script:mode = "default-renderer"
if (StartApp "" $null) {
  Check "with Qt's default renderer, the view's geometry equals the canvas's" { GeometryEqualsCanvas }
  Overlay "user picker" $script:profileX $script:toolbarY $script:centerX $script:centerY
  StopApp
}

$script:mode = "scale2"
$script:scale = 2
if (StartApp "-Dsun.java2d.uiScale=2" "2") {
  Shot "view-shown"
  Check "Qt runs at device pixel ratio 2 beside Compose at scale 2" { StateShows "dpr=2" }
  Check "at scale 2, the view's geometry equals the canvas's" { GeometryEqualsCanvas }
  StopApp
}
$script:scale = 1

$script:mode = "zoom"
Setting "DensityScale" "1.5"
if (StartApp "" $null) {
  Shot "view-shown"
  Check "the view gets the app's zoom 1.5" { StateShows "zoom=1.5" }
  Check "at zoom 1.5, the canvas is as wide as the chat list column, 1.5 x 388 px" { $script:canvasW -eq 582 }
  Check "at zoom 1.5, the view's geometry equals the canvas's" { GeometryEqualsCanvas }
  StopApp
}

$script:mode = "renderer-failure"
$env:QSG_RHI_BACKEND = "vulkan"
$env:VK_ICD_FILENAMES = Join-Path $Out "no-driver.json"
$env:VK_DRIVER_FILES = $env:VK_ICD_FILENAMES
if (StartApp "" $null) {
  Start-Sleep 10
  Shot "without-view"
  Check "when Qt Quick cannot create its renderer, the app's log names the failure" { (AppLog).Contains("sxqt: Failed to initialize graphics backend") }
  Check "when Qt Quick cannot create its renderer, the app shows no view window" { ViewRemoved }
  Check "when Qt Quick cannot create its renderer, the app runs 10 s after its window shows" { -not $script:proc.HasExited }
  StopApp
}

Stop-Job $listenerJob
Get-Content $checks
if ((Select-String -Path $checks -Pattern '^FAIL' -Quiet) -or -not (Select-String -Path $checks -Pattern '^PASS' -Quiet)) {
  Write-Host "Qt view tests failed: $(@(Select-String -Path $checks -Pattern '^FAIL').Count) checks"
  exit 1
}
