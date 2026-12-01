module internal Rbt.VideoEdit.Editor.Timeline

open System
open Rbt.Renderer
open Rbt.VideoEdit
open Rbt.VideoEdit.TimelineView
open Wisp.Layout
open Wisp.Reactive
open Wisp.Tk86Workspace

let private gray n = Color.rgb n n n
let private textAt (x: float) (y: float) (s: string) color =
    DrawGlyphs(vec2 x y, Text.layout (Font.regular ()) 12. s, Solid color)

let private barColor = function
    | KSeq | KLayer -> Color.rgb 71uy 77uy 91uy
    | KSection -> Color.rgb 86uy 69uy 113uy
    | KAudio -> Color.rgb 34uy 106uy 88uy
    | KGraphic -> Color.rgb 114uy 78uy 50uy
    | KBg | KBlank -> Color.rgb 77uy 81uy 90uy
    | _ -> Color.rgb 48uy 87uy 130uy

let private rulerHeight, rowHeight, scrollbarSize = 25., 23., 13.
let private rulerSteps = [| 0.1; 0.25; 0.5; 1.; 2.; 5.; 10.; 15.; 30.; 60.; 120.; 300.; 600. |]
let private playheadInk = Color.rgb 255uy 171uy 110uy
let private rightPad = 10.

let private clip x y w h cmds = Cmd.Clip(rectPath (rect x y w h), NonZero, cmds)

/// The track graphics are a Wisp canvas; both scrollbars and transport chrome are Tk controls.
let view (root: Memo<TItem>) (total: Memo<float>) (head: Signal<float>) seek =
    let pan, vertical = scrollModel (), scrollModel ()
    let mutable scrubbing = false
    let zoom = signal None
    let collapsed = signal Set.empty
    let rows = memo (fun () -> flatten collapsed.Value root.Value |> List.toArray)
    let mutable dragging = None
    let fitScale () = max 0.01 ((pan.Viewport.Peek() - rightPad) / max 0.01 (total.Peek()))
    let scale () = defaultArg (zoom.Peek()) (fitScale ())
    let pixel t = t * scale () - pan.Offset.Peek()
    let seconds x = (x + pan.Offset.Peek()) / scale ()
    let syncExtent () =
        pan.Extent.Value <- max (pan.Viewport.Peek()) (total.Peek() * scale () + rightPad)
        vertical.Extent.Value <- float (rows.Peek().Length) * rowHeight
        scrollTo pan (pan.Offset.Peek())
        scrollTo vertical (vertical.Offset.Peek())
    let fit () =
        batch (fun () ->
            zoom.Value <- None
            syncExtent ()
            scrollTo pan 0.)
    let zoomBy factor =
        if pan.Viewport.Peek() > 0. && total.Peek() > 0. then
            let screenAnchor = Math.Clamp(pixel (head.Peek()), 0., pan.Viewport.Peek())
            let timeAnchor = seconds screenAnchor
            let minScale = fitScale ()
            let newScale = Math.Clamp(scale () * factor, minScale, max minScale 6000.)
            batch (fun () ->
                zoom.Value <- Some newScale
                syncExtent ()
                scrollTo pan (timeAnchor * newScale - screenAnchor))
    let wheelZoom dy = if dy <> 0. then zoomBy (1.2 ** (-dy / 40.))
    effect (fun () ->
        let r = root.Value
        batch (fun () ->
            collapsed.Value <- initialCollapsed 1 r
            scrollTo vertical 0.
            fit ())) |> ignore
    effect (fun () ->
        rows.Value |> ignore
        syncExtent ()) |> ignore
    effect (fun () ->
        let _ = zoom.Value, head.Value, pan.Offset.Value, vertical.Offset.Value
        Scheduler.requestFrame ()) |> ignore

    let ruler =
        canvas 0. rulerHeight (fun x y w h ->
            let density = scale ()
            let interval = rulerSteps |> Array.tryFind (fun step -> density * step >= 70.) |> Option.defaultValue (max 600. (75. / density))
            let start = ceil (seconds 0. / interval) * interval
            let finish = seconds w
            let ph = pixel (head.Peek())
            let ticks =
                [ for i = 0 to max 0 (int ((finish - start) / interval)) do
                    let t = start + float i * interval
                    let dx = x + pixel t
                    let seconds = int t % 60
                    let time = if interval < 1. then sprintf "%d:%04.1f" (int t / 60) (float seconds + (t - floor t)) else sprintf "%d:%02d" (int t / 60) seconds
                    yield FillRect(rect dx (y + h - 6.) 1. 5., gray 117uy)
                    yield textAt (dx + 4.) (y + 15.) time (gray 232uy)
                  if ph >= 0. && ph < w then
                    let px = x + ph
                    yield FillTri(vec2 (px - 5.) (y + h - 8.), vec2 (px + 6.) (y + h - 8.), vec2 px (y + h), playheadInk) ]
            [ FillRect(rect x y w h, gray 49uy); clip x y w h ticks ])
    ruler.OnPointer <- Some(fun kind x _ ->
        if kind = Down then Focus.blur (); scrubbing <- true
        seek (seconds (Math.Clamp(x, 0., ruler.Size.W)))
        if kind = Up then scrubbing <- false)
    ruler.OnScroll <- Some wheelZoom

    let visible height =
        let offset = vertical.Offset.Peek()
        let all = rows.Peek()
        all, int (offset / rowHeight), min (all.Length - 1) (int (ceil ((offset + height) / rowHeight)) - 1), offset
    let labels =
        canvas 0. 0. (fun x y w h ->
            let all, first, last, offset = visible h
            let state = collapsed.Peek()
            [ FillRect(rect x y w h, gray 228uy)
              clip x y w h
                [ for i = first to last do
                    let row = all[i]
                    let ly = y + float i * rowHeight - offset
                    let lx = x + 9. + float row.Depth * 13.
                    if i % 2 <> 0 then yield FillRect(rect x ly w rowHeight, gray 216uy)
                    if row.HasChildren then
                        let cy = ly + 11.
                        let ink = gray 56uy
                        if Set.contains row.Path state then
                            yield FillTri(vec2 lx (cy - 4.), vec2 lx (cy + 4.), vec2 (lx + 5.) cy, ink)
                        else
                            yield FillTri(vec2 (lx - 1.) (cy - 2.), vec2 (lx + 7.) (cy - 2.), vec2 (lx + 3.) (cy + 3.), ink)
                    yield textAt (lx + 13.) (ly + 16.) row.Item.Label (gray 30uy) ] ])
    labels.OnPointer <- Some(fun kind _ y ->
        if kind = Down then
            Focus.blur ()
            let all = rows.Peek()
            let i = int ((y + vertical.Offset.Peek()) / rowHeight)
            if i < all.Length && all[i].HasChildren then
                let p = all[i].Path
                collapsed.Update (fun state -> if Set.contains p state then Set.remove p state else Set.add p state))
    labels.OnScroll <- Some(fun dy -> scrollTo vertical (vertical.Offset.Peek() + dy))

    let track =
        canvas 0. 0. (fun x y w h ->
            let all, first, last, offset = visible h
            let density = scale ()
            let ph = pixel (head.Peek())
            [ FillRect(rect x y w h, gray 31uy)
              clip x y w h
                [ for i = first to last do
                    let item = all[i].Item
                    let ly = y + float i * rowHeight - offset
                    if i % 2 <> 0 then yield FillRect(rect x ly w rowHeight, gray 36uy)
                    let start = pixel (float item.Start)
                    let finish = start + max 2. (float item.Dur * density)
                    let left, right = max 0. start, min w finish
                    if left < right then
                        let r = rect (x + left) (ly + 3.) (right - left) (rowHeight - 6.)
                        yield FillRect(r, barColor item.Kind)
                        let label =
                            match item.Adorns with
                            | [] -> item.Label
                            | adorns -> item.Label + "  ·  " + String.concat "  ·  " adorns
                        if right - left > 22. then
                            yield clip (x + left) (ly + 3.) (right - left) (rowHeight - 6.)
                                    [ textAt (x + left + 5.) (ly + 15.) label (gray 244uy) ]
                  if ph >= 0. && ph < w then yield FillRect(rect (x + ph) y 1. h, playheadInk) ] ])
    track.OnPointer <- Some(fun kind x _ ->
        match kind with
        | Down -> Focus.blur (); dragging <- Some (x, pan.Offset.Peek()); seek (seconds x)
        | Move -> dragging |> Option.iter (fun (start, offset) -> scrollTo pan (offset + start - x))
        | Up -> dragging <- None)
    track.OnScroll <- Some wheelZoom

    let e = Element()
    let horizontalBar, verticalBar = scrollbar false pan, scrollbar true vertical
    for child in [ruler; labels; track; horizontalBar; verticalBar] do
        child.Parent <- Some e
        e.Children.Add child
    e.LayoutFn <- fun e c ->
        e.Size <- BoxConstraints.constrain c { W = 800.; H = min 286. (0.42 * c.MaxH) }
        let w, h = e.Size.W, e.Size.H
        let gutter = min 206. (w * 0.31)
        let barW, barH = min scrollbarSize (max 0. (w - gutter)), min scrollbarSize h
        let rh = min rulerHeight (h - barH)
        let trackW, trackH = w - gutter - barW, h - rh - barH
        let place (el: Element) x y w h =
            el.X <- x; el.Y <- y; el.Layout(BoxConstraints.tightWH w h)
        place ruler gutter 0. trackW rh
        place labels 0. rh gutter trackH
        place track gutter rh trackW trackH
        place horizontalBar gutter (rh + trackH) trackW barH
        place verticalBar (gutter + trackW) rh barW trackH
        pan.Viewport.Value <- trackW
        vertical.Viewport.Value <- trackH
        syncExtent ()
    e.PaintFn <- fun e x y ->
        [ yield FillRect(rect x y e.Size.W e.Size.H, gray 209uy)
          if e.Size.H >= rulerHeight && ruler.X > 70. then yield textAt (x + 9.) (y + 17.) "Composition" (gray 36uy)
          for child in e.Children do
              if child.Size.W > 0. && child.Size.H > 0. then yield! child.Paint(x, y) ]
    e, fit, zoomBy, (fun () -> scrubbing || dragging.IsSome)
