module Rbt.VideoEdit.Editor.Program

open System
open System.Diagnostics
open System.Globalization
open System.IO
open System.Threading.Tasks
open Rbt.Renderer
open Rbt.VideoEdit
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Controls
open Wisp.Tk86Editors
open Wisp.Tk86FilePicker
open Wisp.Tk86Forms
open Wisp.Tk86Menus

[<NoEquality; NoComparison>]
type private Document =
    { Path: string
      Source: string
      Config: RenderConfig
      Clip: Clip
      Timeline: TimelineView.TItem
      Duration: float
      Streams: ResizeArray<Video.StreamSource> }
    interface IDisposable with
        member d.Dispose() = for stream in d.Streams do (stream :> IDisposable).Dispose()

let private loadDocument path source =
    let path = Path.GetFullPath path
    let directory = Path.GetDirectoryName path
    let streams = ResizeArray<Video.StreamSource>()
    let resolve (asset: string) =
        match Uri.TryCreate(asset, UriKind.Absolute) with
        | true, uri when not uri.IsFile -> asset
        | _ ->
            let local = Path.GetFullPath(asset, directory)
            let resolved =
                if File.Exists local then local
                else
                    let sibling = Path.GetFullPath(asset, Path.Combine(directory, ".."))
                    if File.Exists sibling then sibling else Path.GetFullPath asset
            if not (File.Exists resolved) then raise (FileNotFoundException("Media not found: " + asset, resolved))
            resolved
    let openVideo asset start length w h fps =
        let stream = Video.stream asset start length w h fps
        streams.Add stream
        stream
    try
        let config, clip = Sexp.loadDocWithMedia resolve openVideo source
        let length = float (duration clip)
        if config.W <= 0 || config.H <= 0 || config.Fps <= 0 then
            invalidArg "source" "Frame width, height and rate must be positive."
        if not (Double.IsFinite length) || length < 0. then invalidArg "source" "Invalid timeline duration."
        { Path = path; Source = source; Config = config; Clip = clip; Duration = length
          Timeline = TimelineView.build clip; Streams = streams }
    with _ ->
        for stream in streams do (stream :> IDisposable).Dispose()
        reraise ()

let private formatTime fps frame =
    let seconds = frame / fps
    sprintf "%02d:%02d:%02d:%02d" (seconds / 3600) (seconds / 60 % 60) (seconds % 60) (frame % fps)

let private gray n = Color.rgb n n n
let private ink, hint, surface = gray 25uy, gray 75uy, gray 217uy
let private enabled () = false
let private action title disabled invoke = button (fun () -> title) disabled invoke
let private caption s = text 12. ink s
let private valueText f = textf 12. ink false f
let private heading s = textBold 14. ink s
let private named name enabled invoke = Command ({ label name with Enabled = enabled; Underline = Some 0 }, invoke)
let private shortcut name chord (key: char) shift enabled invoke =
    let key = { Text = chord; KeySym = uint32 key; Shift = shift; Ctrl = true; Alt = false }
    Command ({ label name with Enabled = enabled; Underline = Some 0; Shortcut = Some key }, invoke)

let private textWidget columns rows contents readOnly =
    let widget = textEditor columns rows contents readOnly
    let e = widget.Control.Element
    // Platform scroll deltas are positive down, while Tk's text bindings expect wheel-up deltas.
    e.OnScroll <- e.OnScroll |> Option.map (fun handle -> fun dy -> handle (-dy))
    widget

[<EntryPoint>]
let main (argv: string[]) =
    Theme.useBoldFont Theme.defaultBoldFontPath
    let shot = Array.tryFindIndex ((=) "--shot") argv
    let docPath =
        argv |> Array.tryFind (fun s -> s.EndsWith(".sexp", StringComparison.OrdinalIgnoreCase))
        |> Option.defaultWith (fun () -> Path.Combine(AppContext.BaseDirectory, "docs", "features.sexp"))
    let first = loadDocument docPath (File.ReadAllText docPath)
    let document = refSignal first
    let source, saved = signal first.Source, signal first.Source
    let notes, note = signal "", signal ""
    let head, playing = signal 0., signal false
    let total = memo (fun () -> document.Value.Duration)
    let timelineRoot = memo (fun () -> document.Value.Timeline)
    let draft () = source.Value <> document.Value.Source
    let unsaved () = source.Value <> saved.Value || document.Value.Source <> saved.Value
    let status = signal "Ready"
    let rendering = signal false
    let renderStatus = signal ""
    let resChoice, fpsChoice, qualityChoice = signal 0, signal 0, signal 0
    let sw = Stopwatch.StartNew()
    let mutable tickPending = false
    let mutable lastTick = 0.
    let mutable timelineGesture = fun () -> false
    let lastFrame (d: Document) = max 0 (int (ceil (d.Duration * float d.Config.Fps)) - 1)
    let frameAt (d: Document) t = Math.Clamp(int (floor (t * float d.Config.Fps + 1e-8)), 0, lastFrame d)
    let seek t =
        let d = document.Peek()
        head.Value <- Math.Clamp(t, 0., float (lastFrame d) / float d.Config.Fps)
        lastTick <- sw.Elapsed.TotalSeconds
    let step delta () =
        playing.Value <- false
        let d = document.Peek()
        seek (float (frameAt d (head.Peek()) + delta) / float d.Config.Fps)
    let goStart () = playing.Value <- false; seek 0.
    let rec requestTick () =
        if playing.Peek() && not tickPending then
            tickPending <- true
            Wisp.Host.setTimeout.Value (max 1 (1000 / (document.Peek().Config.Fps))) (fun () ->
                tickPending <- false
                if playing.Peek() then
                    let now = sw.Elapsed.TotalSeconds
                    let elapsed = now - lastTick
                    lastTick <- now
                    if not (timelineGesture ()) then
                        head.Value <- (head.Peek() + elapsed) % (total.Peek())
                    requestTick ())
    let togglePlay () =
        if total.Peek() > 0. then
            playing.Update not
            lastTick <- sw.Elapsed.TotalSeconds
            requestTick ()

    let backend = Raster.create ()
    let mutable cached = None
    // Keep exactly one raster job in flight. Scrubbing and playback can update the
    // playhead without waiting for FFmpeg, and the next paint samples the newest time.
    let mutable pending: (Document * Task) option = None
    let rasterize (d: Document) frame =
        try Ok (renderFrameTo d.Config { W = float d.Config.W; H = float d.Config.H } d.Clip backend frame)
        with ex -> Error ex.Message
    let previewFrame d frame =
        match cached with
        | Some (at, result) when at = frame -> Some result
        | _ when shot.IsSome -> Some (rasterize d frame)
        | _ ->
            if pending.IsNone then
                let job = Task.Run(fun () ->
                    let result = rasterize d frame
                    Wisp.Host.uiPost.Value (fun () ->
                        pending <- None
                        if obj.ReferenceEquals(d, document.Peek()) then cached <- Some (frame, result)
                        else (d :> IDisposable).Dispose()
                        Scheduler.requestFrame ()))
                pending <- Some (d, job)
            cached |> Option.map snd
    let replaceDocument next resetHead =
        let previous = document.Peek()
        cached <- None
        batch (fun () ->
            playing.Value <- false
            document.Value <- next
            source.Value <- next.Source
            seek (if resetHead then 0. else head.Peek()))
        if not (pending |> Option.exists (fun (d, _) -> obj.ReferenceEquals(d, previous))) then
            (previous :> IDisposable).Dispose()
    let apply () =
        if not (draft ()) then true else
        try
            let next = loadDocument (document.Peek().Path) (source.Peek())
            replaceDocument next false
            status.Value <- "Changes applied to preview and timeline."
            true
        with ex ->
            status.Value <- "Cannot apply source: " + ex.Message
            false
    let revert () =
        source.Value <- document.Peek().Source
        status.Value <- "Reverted to the applied source."
    let save () =
        if apply () then
            let d = document.Peek()
            try
                File.WriteAllText(d.Path, d.Source)
                saved.Value <- d.Source
                status.Value <- "Saved " + Path.GetFileName d.Path
            with
            | :? IOException as ex -> status.Value <- "Cannot save: " + ex.Message
            | :? UnauthorizedAccessException as ex -> status.Value <- "Cannot save: " + ex.Message
    let sendNote (s: string) =
        let s = s.Trim()
        if s <> "" then
            notes.Value <- if notes.Peek() = "" then s else notes.Peek() + "\n\n" + s
            note.Value <- ""
            status.Value <- "Editor note added to this session."

    let view showExport =
        let mutable openDocument = ignore
        let mutable export = ignore
        let canExport () = not (draft ()) && total.Value > 0.
        let menus =
            [ menu { label "File" with Underline = Some 0 }
                [ shortcut "Open project…" "Ctrl+O" 'o' false (fun () -> true) (fun () -> openDocument ())
                  shortcut "Save project" "Ctrl+S" 's' false unsaved save ]
              menu { label "Edit" with Underline = Some 0 }
                [ named "Apply source changes" draft (fun () -> apply () |> ignore)
                  named "Revert draft" draft revert ]
              menu { label "Render" with Underline = Some 0 }
                [ shortcut "Export MP4…" "Ctrl+R" 'r' false canExport (fun () -> export ()) ] ]
        shell menus (fun host ->
            let chooseProject () =
                let current = document.Peek()
                let options =
                    { InitialDirectory = Path.GetDirectoryName current.Path; InitialName = ""
                      Filters = [| { Label = "VideoEdit projects (*.sexp)"; Patterns = [| "*.sexp" |] } |] }
                openFile host options (function
                    | None -> ()
                    | Some path ->
                        try
                            let next = loadDocument path (File.ReadAllText path)
                            batch (fun () ->
                                replaceDocument next true
                                saved.Value <- next.Source
                                notes.Value <- ""
                                note.Value <- ""
                                status.Value <- "Opened " + Path.GetFileName next.Path)
                        with ex -> status.Value <- "Cannot open project: " + ex.Message)
            openDocument <- fun () ->
                if not (unsaved ()) then chooseProject ()
                else
                    host.ShowDialog(fun () ->
                        let discard () = host.Dismiss (); chooseProject ()
                        let proceed = action "Discard and Open…" enabled discard
                        let cancel = action "Cancel" enabled host.Dismiss
                        { Content = dialogCard "Open another project" (caption "This project has unsaved changes.") [proceed.Element; cancel.Element]
                          FocusOrder = [cancel; proceed]; OnAccept = Some host.Dismiss; OnDismiss = ignore })

            export <- fun () ->
                host.ShowDialog(fun () ->
                    let d = document.Peek()
                    let config = d.Config
                    let output = Path.Combine("out", Path.GetFileNameWithoutExtension d.Path + ".mp4")
                    let resolutions = [| "Source", (config.W, config.H); "1080p", (1920, 1080); "720p", (1280, 720); "480p", (854, 480) |]
                    let fps = [| "Source", config.Fps; "24", 24; "30", 30; "60", 60 |]
                    let quality = [| "High", (18, "slow"); "Medium", (20, "medium"); "Fast", (23, "veryfast") |]
                    let busy () = rendering.Value
                    let start () =
                        if not (rendering.Peek()) then
                            let _, (w, h) = resolutions[resChoice.Peek()]
                            let _, rate = fps[fpsChoice.Peek()]
                            let _, (crf, preset) = quality[qualityChoice.Peek()]
                            let options = { config with W = w; H = h; Fps = rate; Crf = crf; Preset = preset; Output = output }
                            try
                                Directory.CreateDirectory(Path.GetDirectoryName output) |> ignore
                                // Use independent decoder windows; exporting must not seek the interactive preview.
                                let exportDoc = loadDocument d.Path d.Source
                                rendering.Value <- true
                                renderStatus.Value <- sprintf "Rendering %d × %d at %d fps…" w h rate
                                status.Value <- renderStatus.Peek()
                                Task.Run(fun () ->
                                    use owned = exportDoc
                                    let message =
                                        try renderToMp4 options owned.Clip; "Wrote " + output
                                        with ex -> "Render failed: " + ex.Message
                                    Wisp.Host.uiPost.Value (fun () ->
                                        batch (fun () ->
                                            renderStatus.Value <- message
                                            status.Value <- message
                                            rendering.Value <- false))) |> ignore
                            with ex -> renderStatus.Value <- "Cannot start render: " + ex.Message
                    let choices title (names: string[]) (selection: Signal<int>) =
                        let buttons = names |> Array.mapi (fun i name -> radio (fun () -> name) i (fun () -> selection.Value) busy (fun j -> selection.Value <- j)) |> Array.toList
                        rowA MStart CCenter 4. (fixedWidth 89. (caption title) :: List.map (fun b -> b.Element) buttons), buttons
                    let res, resButtons = choices "Resolution" (Array.map fst resolutions) resChoice
                    let frameRate, fpsButtons = choices "Frame rate" (Array.map fst fps) fpsChoice
                    let qual, qualityButtons = choices "Quality" (Array.map fst quality) qualityChoice
                    let close = action "Close" enabled host.Dismiss
                    let render = action "Render" busy start
                    let body = columnA MStart CStart 8. [ res; frameRate; qual; caption ("Output: " + output); valueText (fun () -> renderStatus.Value) ]
                    { Content = dialogCard "Render to MP4" body [render.Element; close.Element]
                      FocusOrder = resButtons @ fpsButtons @ qualityButtons @ [render; close]
                      OnAccept = Some start; OnDismiss = ignore })
            if showExport then export ()

            let previewPage () =
                let preview =
                    canvasFill (fun x y w h ->
                        let back = FillRect(rect x y w h, gray 15uy)
                        if w <= 0. || h <= 0. then [] else
                        let d = document.Peek()
                        match previewFrame d (frameAt d (head.Peek())) with
                        | Some (Ok fb) ->
                            let scale = min (w / float fb.W) (h / float fb.H)
                            let dw, dh = float fb.W * scale, float fb.H * scale
                            [ back; DrawImage(fb, rect 0. 0. (float fb.W) (float fb.H), rect (x + (w - dw)/2.) (y + (h - dh)/2.) dw dh, true) ]
                        | Some (Error message) ->
                            let glyphs = Text.layout (Font.regular ()) 14. ("Cannot preview: " + message)
                            [ back; Cmd.Clip(rectPath (rect x y w h), NonZero, [DrawGlyphs(vec2 (x+12.) (y+24.), glyphs, Solid (gray 232uy))]) ]
                        | None -> [back])
                preview.OnPointer <- Some(fun kind _ _ -> if kind = Down then Focus.blur ())
                effect (fun () -> let _ = document.Value, head.Value in Scheduler.requestFrame ()) |> ignore
                let tracks, fit, zoom, gesture = Timeline.view timelineRoot total head seek
                timelineGesture <- gesture
                let play = button (fun () -> if playing.Value then "Pause" else "Play") (fun () -> total.Value = 0.) togglePlay
                let time =
                    valueText (fun () ->
                        let d = document.Value
                        let show = formatTime d.Config.Fps
                        show (frameAt d head.Value) + " / " + show (int (ceil (d.Duration * float d.Config.Fps))))
                let transport =
                    toolbar [ (action "Start" enabled goStart).Element; (action "< Frame" enabled (step -1)).Element; play.Element
                              (action "Frame >" enabled (step 1)).Element; toolbarSeparator (); expanded 1 time
                              (action "−" enabled (fun () -> zoom (1. / 1.5))).Element
                              (action "+" enabled (fun () -> zoom 1.5)).Element; (action "Fit" enabled fit).Element ]
                columnA MStart CStretch 0. [ expanded 1 preview; transport; tracks ]

            let sourcePage () =
                let editor = textWidget 76 20 source enabled
                let actions = toolbar [ (action "Apply Changes" (fun () -> not (draft ())) (fun () -> apply () |> ignore)).Element
                                        (action "Revert Draft" (fun () -> not (draft ())) revert).Element
                                        expanded 1 (valueText (fun () -> if draft () then "Draft not applied" else "Preview matches source")) ]
                let mutable path = document.Peek().Path
                effect (fun () ->
                    let next = document.Value.Path
                    if next <> path then
                        path <- next
                        editor.Select 0 0) |> ignore
                columnA MStart CStretch 0. [actions; expanded 1 editor.Control.Element]
            let book =
                notebook [ { Key = "preview"; Title = (fun () -> "Preview"); Closable = false; Build = previewPage }
                           { Key = "source"; Title = (fun () -> "Source"); Closable = false; Build = sourcePage } ] None
            let noteHistory = textWidget 20 9 notes (fun () -> true)
            effect (fun () ->
                let text = notes.Value
                noteHistory.Select text.Length text.Length) |> ignore
            let noteBox = queryField 18 note enabled sendNote (fun () -> note.Value <- ""; Focus.blur ())
            let add = action "Add" (fun () -> String.IsNullOrWhiteSpace note.Value) (fun () -> sendNote (note.Peek()))
            let project =
                columnA MStart CStretch 9.
                    [ heading "Project"
                      textf 16. ink true (fun () -> Path.GetFileName (document.Value.Path))
                      valueText (fun () -> let c = document.Value.Config in sprintf "%d × %d · %d fps" c.W c.H c.Fps)
                      textf 12. hint false (fun () ->
                          let d = document.Value
                          sprintf "%d footage · %d audio" d.Streams.Count (List.length (collectAudio d.Clip)))
                      text 12. hint "Edit the composition in Source."
                      text 12. hint "Apply to update preview and timeline."
                      heading "Editor Notes"
                      text 12. hint "Notes are kept in this session only."
                      expanded 1 noteHistory.Control.Element
                      rowA MStart CCenter 4. [expanded 1 noteBox.Control.Element; add.Element] ] |> padding 12.
            let chrome =
                toolbar [ (action "Open…" enabled (fun () -> openDocument ())).Element
                          (action "Save" (fun () -> not (unsaved ())) save).Element
                          toolbarSeparator ()
                          (action "Export MP4…" (fun () -> not (canExport ())) (fun () -> export ())).Element
                          expanded 1 (valueText (fun () ->
                              if draft () then "Source edits not applied" elif unsaved () then "Applied changes not saved" else "CPU preview")) ]
            let footer = statusBar [ { Text = (fun () -> status.Value); Width = None }
                                     { Text = (fun () -> "Space: Play   ← / →: Step   Home: Start"); Width = Some 242. } ]
            let workspace = rowA MStart CStretch 3. [expanded 1 project; expanded 4 book.Control.Element]
            let screen = columnA MStart CStretch 0. [chrome; expanded 1 workspace; footer]
            screen.OnPreviewKeyDown <- Some(fun _ sym shift ctrl alt ->
                if not (shift || ctrl || alt) && book.Active () = Some "preview" && Focus.currentId.Peek() = 0 then
                    match sym with
                    | 0x20u -> togglePlay (); true
                    | 0xff51u -> step -1 (); true
                    | 0xff53u -> step 1 (); true
                    | 0xff50u -> goStart (); true
                    | _ -> false
                else false)
            background surface screen)

    try
        match shot with
        | Some i when i + 1 < argv.Length ->
            let t =
                if i + 2 >= argv.Length then 6. else
                match Double.TryParse(argv[i + 2], NumberStyles.Float, CultureInfo.InvariantCulture) with
                | true, t when Double.IsFinite t -> t
                | _ -> 6.
            seek t
            Wisp.Host.shot 1500 940 (fun () -> view (Array.contains "--dialog" argv)) argv[i + 1]
            eprintfn "[editor] wrote %s" argv[i + 1]
            0
        | Some _ -> eprintfn "Usage: Rbt.VideoEdit.Editor [document.sexp] [--shot output.png [seconds] [--dialog]]"; 2
        | None ->
            Wisp.Host.run "VideoEdit — Editor" 1500 940 (fun () -> view false)
            0
    finally
        let current = document.Peek()
        match pending with
        | Some (d, job) ->
            job.GetAwaiter().GetResult()
            if not (obj.ReferenceEquals(d, current)) then (d :> IDisposable).Dispose()
        | None -> ()
        (current :> IDisposable).Dispose()
