(* plot.sml -- pure-SML charting onto the sml-image RGBA8 canvas.

   See plot.sig for the contract.  The file has two halves:

     1. the layout maths (clamp / niceNum / niceAxis / ticks / extent /
        project) -- small, total, deterministic, and unit-tested; it uses only
        the four basic arithmetic ops plus integer powers of ten, so axis
        selection is bit-identical across compilers; and

     2. `render`, which wires that maths to sml-raster (shapes) and sml-font
        (all text) to compose a chart.  Rendering builds the image from
        scratch, performs no I/O, and never mutates its inputs. *)

structure Plot :> PLOT =
struct
  structure I = Image
  structure R = Raster
  structure F = Font

  type rgba8 = I.rgba8

  datatype series =
      Line    of (real * real) list
    | Bar     of (string * real) list
    | Scatter of (real * real) list
    | Hist    of real list
    | Area    of (real * real) list
    | Pie     of (string * real) list

  type axes = { xlabel : string, ylabel : string, grid : bool }

  type chart =
    { width  : int
    , height : int
    , series : series list
    , title  : string
    , axes   : axes
    , legend : bool }

  (* The bundled bitmap font, parsed once at module load (no runtime I/O). *)
  val font = F.parseBdf FontData.bdf

  (* ================= layout maths (pure, tested) ================= *)

  fun clamp (lo : real) (hi : real) (v : real) : real =
    let val (lo, hi) = if hi < lo then (hi, lo) else (lo, hi)
    in if v < lo then lo else if v > hi then hi else v end

  (* Deterministic round-half-up: floor(x + 0.5).  Unlike Real.round (ties to
     even, and historically compiler-dependent on exact halves) this is
     bit-identical across MLton and Poly/ML for identical real inputs, which is
     what keeps a rendered chart byte-stable across compilers. *)
  fun iround x = Real.floor (x + 0.5)

  (* 10^e for integer e, by repeated multiply/divide (deterministic). *)
  fun ipow10 e =
    if e = 0 then 1.0
    else if e > 0 then 10.0 * ipow10 (e - 1)
    else ipow10 (e + 1) / 10.0

  (* floor(log10 x) for x > 0, found by comparison only -- no transcendentals,
     so it is bit-stable across MLton and Poly/ML even at exact powers of ten. *)
  fun exp10Floor x =
    let
      fun up e = if ipow10 (e + 1) <= x then up (e + 1) else e
      fun dn e = if ipow10 e > x then dn (e - 1) else e
    in
      if x >= 1.0 then up 0 else dn ~1
    end

  (* `f <= bound` with room for the rounding error of f = x / 10^e *)
  fun atMost (f, bound) = f <= bound * (1.0 + 1E~9)

  fun niceNum (x, round) =
    if x <= 0.0 orelse not (Real.isFinite x) then 0.0
    else
      let
        val e = exp10Floor x
        val p = ipow10 e
        val f = x / p
        val nf =
          if round then
            (if f < 1.5 then 1.0
             else if f < 3.0 then 2.0
             else if f < 7.0 then 5.0
             else 10.0)
          else
            (if atMost (f, 1.0) then 1.0
             else if atMost (f, 2.0) then 2.0
             else if atMost (f, 5.0) then 5.0
             else 10.0)
        val nice = nf * p
      in
        (* above 1E308 the next nice number may not be representable *)
        if Real.isFinite nice then nice else x
      end

  (* floor/ceiling of a tick quotient, treating a value within rounding error of
     an integer as that integer *)
  fun nearInt q =
    let
      val n = Real.realFloor (q + 0.5)
      val tol = Real.min (0.01, 1E~9 + 1E~15 * Real.abs q)
    in if Real.abs (q - n) <= tol then SOME n else NONE end
  fun floorTol q = case nearInt q of SOME n => n | NONE => Real.realFloor q
  fun ceilTol q = case nearInt q of SOME n => n | NONE => Real.realCeil q

  (* `least` around x, or more where x is too large for that to change it *)
  fun flatPad (least, x) =
    let val m = Real.abs x in if m < 1E15 then least else m / 1000.0 end

  fun finiteOr (x, alt) = if Real.isFinite x then x else alt

  (* A range this wide overflows the arithmetic below; it gets one tick at each
     end and one in the middle. *)
  fun hugeRange (lo, hi) = not (hi - lo <= 1E307)

  fun niceAxis (lo, hi, target) =
    if not (Real.isFinite lo andalso Real.isFinite hi)
    then niceAxis (0.0, 1.0, target)
    else
    let
      val target = if target < 2 then 2 else target
      val (lo, hi) =
        if Real.== (lo, hi)
        then let val d = flatPad (0.5, lo)
             in (finiteOr (lo - d, lo), finiteOr (hi + d, hi)) end
        else (Real.min (lo, hi), Real.max (lo, hi))
    in
      if hugeRange (lo, hi)
      then { lo = lo, hi = hi, step = hi / 2.0 - lo / 2.0 }
      else
        let
          val range = niceNum (hi - lo, false)
          val step = niceNum (range / real (target - 1), true)
          val step = if step <= 0.0 then 1.0 else step
          val nlo = finiteOr (floorTol (lo / step) * step, lo)
          val nhi = finiteOr (ceilTol (hi / step) * step, hi)
          (* a subnormal range can round to a single tick *)
          val nhi = if nhi <= nlo then nlo + step else nhi
        in
          { lo = nlo, hi = nhi, step = step }
        end
    end

  fun ticks (lo, hi, target) =
    let
      val { lo = a, hi = b, step } = niceAxis (lo, hi, target)
    in
      if hugeRange (a, b) then [a, a + step, b]
      else
        let
          val cnt = iround ((b - a) / step)
          val cnt = if cnt < 0 then 0 else cnt
        in
          List.tabulate (cnt + 1, fn i => finiteOr (a + real i * step, b))
        end
    end

  fun extent xs =
    case List.filter Real.isFinite xs of
      [] => (0.0, 1.0)
    | x0 :: rest =>
        let
          val lo = foldl (fn (x, m) => Real.min (x, m)) x0 rest
          val hi = foldl (fn (x, m) => Real.max (x, m)) x0 rest
        in
          if Real.== (lo, hi)
          then let val d = flatPad (1.0, lo)
               in (finiteOr (lo - d, lo), finiteOr (hi + d, hi)) end
          else (lo, hi)
        end

  fun project { dlo, dhi, plo, phi } v =
    if Real.== (dlo, dhi) then (plo + phi) / 2.0
    else if Real.isFinite (dhi - dlo)
    then plo + (v - dlo) / (dhi - dlo) * (phi - plo)
    else plo + (v / 2.0 - dlo / 2.0) / (dhi / 2.0 - dlo / 2.0) * (phi - plo)

  (* ================= small rendering helpers ================= *)

  fun rgba (r, g, b) : rgba8 =
    { r = Word8.fromInt r, g = Word8.fromInt g, b = Word8.fromInt b, a = 0w255 }

  (* palette *)
  val cBg     = rgba (18, 20, 28)
  val cPanel  = rgba (28, 32, 44)
  val cBorder = rgba (70, 78, 104)
  val cGrid   = rgba (44, 50, 68)
  val cAxis   = rgba (150, 160, 185)
  val cText   = rgba (224, 230, 242)
  val cMuted  = rgba (150, 160, 185)

  val seriesPalette =
    Vector.fromList
      [ rgba (120, 210, 235)   (* cyan *)
      , rgba (240, 190,  96)   (* amber *)
      , rgba (130, 220, 150)   (* green *)
      , rgba (235, 120, 140)   (* pink *)
      , rgba (180, 150, 240)   (* violet *)
      , rgba (240, 140,  90)   (* orange *)
      , rgba (100, 140, 240)   (* blue *)
      , rgba (215, 225, 110)   (* lime *)
      , rgba (190, 140, 110)   (* brown *)
      , rgba (225, 120, 220) ] (* magenta *)

  fun seriesColor i = Vector.sub (seriesPalette, i mod Vector.length seriesPalette)

  (* Colour of wedge i of n.  The last wedge touches the first, so when the
     palette wraps to give both the same colour the last takes another. *)
  fun wedgeColor (i, n) =
    if i > 0 andalso i = n - 1 andalso i mod Vector.length seriesPalette = 0
    then seriesColor 4 else seriesColor i

  fun seriesLabel s =
    case s of
      Line _    => "line"
    | Bar _     => "bars"
    | Scatter _ => "scatter"
    | Hist _    => "histogram"
    | Area _    => "area"
    | Pie _     => "pie"

  (* decimal places needed to show a tick step without losing it *)
  fun decimalsFor step =
    if step <= 0.0 then 0
    else
      let
        fun go (s, d) = if s >= 0.999999 orelse d >= 6 then d else go (s * 10.0, d + 1)
      in
        go (step, 0)
      end

  fun padLeftZeros (s, width) =
    if String.size s >= width then s
    else padLeftZeros ("0" ^ s, width)

  (* floor(x + 0.5) as an IntInf: tick values need not fit in an int *)
  fun iroundL x = Real.toLargeInt IEEEReal.TO_NEGINF (x + 0.5)

  (* deterministic fixed-decimal formatting via integer rounding *)
  fun fmtNum (v, d) =
    let
      val neg = v < 0.0
      val n = iroundL (Real.abs v * ipow10 d)
      val digits = padLeftZeros (IntInf.toString n, d + 1)
      val k = String.size digits - d
      val body =
        if d <= 0 then digits
        else String.substring (digits, 0, k) ^ "." ^ String.extract (digits, k, NONE)
    in
      if neg andalso n <> 0 then "-" ^ body else body
    end

  (* mantissa-and-exponent form ("2.5e9", "-1e-7"), exact to the digit of 10^e *)
  fun fmtSci (v, e) =
    let
      val n = iroundL (Real.abs v / ipow10 e)
      val digits = IntInf.toString n
      val x = e + String.size digits - 1
      val frac = Substring.string
                   (Substring.dropr (fn c => c = #"0")
                      (Substring.full (String.extract (digits, 1, NONE))))
    in
      if n = 0 then "0"
      else (if v < 0.0 then "-" else "")
           ^ String.substring (digits, 0, 1)
           ^ (if frac = "" then "" else "." ^ frac)
           ^ (if x = 0 then ""
              else "e" ^ (if x < 0 then "-" else "") ^ Int.toString (Int.abs x))
    end

  (* The labels of an axis: fixed-point, or mantissa-and-exponent when the step
     is below 1e-6 or a tick is 1e7 or more. *)
  fun tickLabels (step, ts) =
    let
      val big = foldl (fn (t, m) => Real.max (Real.abs t, m)) 0.0 ts
    in
      if step < 0.999999E~6 orelse big >= 0.999999E7 then
        let
          val e = exp10Floor step
          (* the step of a huge range is not a nice number: keep two more digits *)
          val e = if step > 1E306 then e - 2 else e
        in map (fn t => fmtSci (t, e)) ts end
      else
        let val d = decimalsFor step
        in map (fn t => fmtNum (t, d)) ts end
    end

  (* Pick an axis for [lo, hi] with about `target` ticks or fewer: lower the
     target until `need labels` pixels fit between neighbouring ticks. *)
  fun fitAxis (lo, hi, target, pixels, need) =
    let
      val axis = niceAxis (lo, hi, target)
      val ts = ticks (lo, hi, target)
      val labels = tickLabels (#step axis, ts)
      val gap = #step axis / (#hi axis - #lo axis) * real pixels
    in
      if target <= 2 orelse gap >= real (need labels)
      then { axis = axis, ticks = ListPair.zip (ts, labels), labels = labels }
      else fitAxis (lo, hi, target - 1, pixels, need)
    end

  fun textWidth s = #1 (F.measure font s)
  fun maxWidth ls = foldl (fn (l, m) => Int.max (m, textWidth l)) 0 ls

  (* the longest prefix of s at most w pixels wide *)
  fun truncateTo w s =
    if s = "" orelse textWidth s <= w then s
    else truncateTo w (String.substring (s, 0, String.size s - 1))

  (* draw text at scale, returning the new image *)
  fun text img (x, y) scale color s =
    F.drawText img { x = x, y = y, scale = scale, color = color } font s

  (* draw `s` vertically (one char per line) for a y-axis label *)
  fun vtext img (x, y) scale color s =
    let
      val chars = List.tabulate (String.size s, fn i => String.str (String.sub (s, i)))
      val stacked = String.concatWith "\n" chars
    in
      F.drawText img { x = x, y = y, scale = scale, color = color } font stacked
    end

  (* ================= series -> numeric (x, y) contributions ================= *)

  (* integer ceil(sqrt n), by comparison only (deterministic) *)
  fun isqrtCeil n =
    if n <= 1 then 1
    else
      let fun go k = if k * k >= n then k else go (k + 1)
      in go 1 end

  (* Non-finite samples are left out.  `edge j` is the left edge of bin j. *)
  fun histBins samples =
    let
      val samples = List.filter Real.isFinite samples
      val (lo, hi) = extent samples
    in
      if not (Real.isFinite (hi - lo)) then
        (* too wide to subtract: bin at a quarter of the scale *)
        let
          val { nb, counts, edge } = histBins (map (fn s => s / 4.0) samples)
          fun edge' j = finiteOr (4.0 * edge j, if j = 0 then lo else hi)
        in { nb = nb, counts = counts, edge = edge' } end
      else
        let
          val len = List.length samples
          val nb = Int.min (20, Int.max (1, isqrtCeil len))
          val width = (hi - lo) / real nb
          val width = if width > 0.0 then width else 1.0 / real nb
          val counts = Array.array (nb, 0)
          fun bump s =
            let
              val raw = Real.floor ((s - lo) / width)
              val idx = if raw < 0 then 0 else if raw >= nb then nb - 1 else raw
            in
              Array.update (counts, idx, Array.sub (counts, idx) + 1)
            end
          val () = List.app bump samples
        in
          { nb = nb, counts = counts, edge = fn j => lo + width * real j }
        end
    end

  fun finitePt (x, y) = Real.isFinite x andalso Real.isFinite y

  (* Split a point list at its non-finite points into the runs between them. *)
  fun finiteRuns pts =
    let
      fun close ([], runs) = runs
        | close (run, runs) = List.rev run :: runs
      fun loop ([], run, runs) = List.rev (close (run, runs))
        | loop (p :: rest, run, runs) =
            if finitePt p then loop (rest, p :: run, runs)
            else loop (rest, [], close (run, runs))
    in loop (pts, [], []) end

  (* The label and share (0..1) of each wedge; a non-finite value counts as 0. *)
  fun pieShares cells =
    let
      val cells = map (fn (l, v) => (l, if Real.isFinite v then Real.abs v else 0.0)) cells
      fun sum cs = foldl (fn ((_, v), a) => a + v) 0.0 cs
      (* halving enough times keeps the total of huge values finite *)
      fun scaled cs =
        if Real.isFinite (sum cs) then cs
        else scaled (map (fn (l, v) => (l, v / 2.0)) cs)
      val cells = scaled cells
      val total = sum cells
    in map (fn (l, v) => (l, if total > 0.0 then v / total else 0.0)) cells end

  (* x and y values a series contributes to the auto-range computation
     (`extent` drops the non-finite ones) *)
  fun seriesXY s =
    case s of
      Line pts    => ListPair.unzip (List.filter finitePt pts)
    | Scatter pts => ListPair.unzip (List.filter finitePt pts)
    | Bar []      => ([], [0.0])
    (* each bar needs its whole slot, i - 0.5 .. i + 0.5 *)
    | Bar cells   =>
        ([~0.5, real (List.length cells) - 0.5], 0.0 :: map #2 cells)
    | Hist samples =>
        if not (List.exists Real.isFinite samples) then ([], [0.0])
        else
          let
            val { nb, counts, edge } = histBins samples
            val ys = 0.0 :: List.tabulate (nb, fn i => real (Array.sub (counts, i)))
          in ([edge 0, edge nb], ys) end
    (* Area joins the line's points to the zero baseline, so 0 is in range. *)
    | Area pts    =>
        let val (xs, ys) = ListPair.unzip (List.filter finitePt pts)
        in (xs, 0.0 :: ys) end
    (* Pie is not plotted against the numeric axes; it contributes no range. *)
    | Pie _       => ([], [])

  (* ================= render ================= *)

  fun render (chart : chart) =
    let
      val W = Int.max (#width chart, 1)
      val Ht = Int.max (#height chart, 1)
      val { series, title, axes, legend, ... } = chart
      val { xlabel, ylabel, grid } = axes

      (* A chart of pies only has no axes. *)
      val hasAxes = List.null series
                    orelse List.exists (fn Pie _ => false | _ => true) series

      (* The category labels of the x axis, one per bar slot; [] when there is
         no `Bar` and the x axis is numeric.  Where several `Bar` series name
         the same slot, the first one's label is used. *)
      fun mergeLabels (a :: rest, _ :: rest') = a :: mergeLabels (rest, rest')
        | mergeLabels ([], more) = more
        | mergeLabels (ls, []) = ls
      val categories =
        foldl (fn (Bar cells, ls) => mergeLabels (ls, map #1 cells) | (_, ls) => ls)
              [] series
      val categorical = not (List.null categories)

      (* combined data ranges *)
      val allXs = List.concat (map (#1 o seriesXY) series)
      val allYs = List.concat (map (#2 o seriesXY) series)
      val (xlo0, xhi0) = extent allXs
      val (ylo0, yhi0) = extent allYs

      (* margins and axes: the y labels fix the left margin, which fixes the
         width that the x labels have to fit into *)
      val mR = 16
      val mT = if title = "" then 18 else 32
      val mB = 42
      val plotY0 = mT
      val plotY1 = Ht - mB
      val plotH = plotY1 - plotY0
      val yFit = fitAxis (ylo0, yhi0, 5, plotH, fn _ => 9)
      val mL =
        if not hasAxes then 54
        else
          let
            val left = if ylabel = "" then 2 else 14   (* the y label column *)
            val want = left + maxWidth (#labels yFit) + 6
          in Int.max (54, Int.min (want, W div 2)) end
      val plotX0 = mL
      val plotX1 = W - mR
      val plotW = plotX1 - plotX0
      val canPlot = plotW > 4 andalso plotH > 4
      (* a label at the right edge moves left if it is too wide for the margin *)
      val xFit = fitAxis (xlo0, xhi0, 6, plotW, fn ls =>
                   let val w = maxWidth ls in w + 4 + Int.max (0, w div 2 + 1 - mR) end)
      val ya = #axis yFit
      val xlo = if categorical then xlo0 else #lo (#axis xFit)
      val xhi = if categorical then xhi0 else #hi (#axis xFit)
      val ylo = #lo ya and yhi = #hi ya

      fun fx x = project { dlo = xlo, dhi = xhi, plo = real plotX0, phi = real plotX1 } x
      fun fy y = project { dlo = ylo, dhi = yhi, plo = real plotY1, phi = real plotY0 } y
      fun px x = iround (fx x)
      fun py y = iround (fy y)

      (* --- background + panel + frame --- *)
      val img = R.blank (W, Ht) cBg
      val img =
        if canPlot then
          let
            val img = R.fillRect img { x = plotX0, y = plotY0, w = plotW, h = plotH } cPanel
          in img end
        else img

      (* --- gridlines + ticks + tick labels --- *)
      val img =
        if not canPlot orelse not hasAxes then img
        else
          let
            (* y gridlines + labels *)
            fun doY ((t, lbl), im) =
              let
                val yy = py t
                val im =
                  if grid then
                    R.line im { x0 = plotX0, y0 = yy, x1 = plotX1, y1 = yy } cGrid
                  else im
                val im = R.line im { x0 = plotX0 - 4, y0 = yy, x1 = plotX0, y1 = yy } cAxis
                val im = text im (plotX0 - 6 - textWidth lbl, yy - 3) 1 cMuted lbl
              in im end
            val img = foldl doY img (#ticks yFit)

            fun xTick (xx, im) =
              R.line im { x0 = xx, y0 = plotY1, x1 = xx, y1 = plotY1 + 4 } cAxis
            fun xLabel (xx, lbl, im) =
              let
                val lw = textWidth lbl
                val lx = Int.min (xx - lw div 2, W - lw)
              in text im (lx, plotY1 + 6) 1 cMuted lbl end

            (* x gridlines + labels *)
            fun doX ((t, lbl), im) =
              let
                val xx = px t
                val im =
                  if grid then
                    R.line im { x0 = xx, y0 = plotY0, x1 = xx, y1 = plotY1 } cGrid
                  else im
              in xLabel (xx, lbl, xTick (xx, im)) end

            (* category labels: one tick per bar slot.  A label is cut to its
               slot, less a gap; slots too narrow for about three characters share, only
               every `stride`-th being labelled.  Only for a categorical axis:
               one unit of a tiny numeric range can be too many pixels for an
               int. *)
            fun drawCategories im =
              let
                val slotW = fx 1.0 - fx 0.0
                fun strideFrom k = if real k * slotW >= 22.0 orelse k >= W then k
                                   else strideFrom (k + 1)
                val stride = strideFrom 1
                val labelW = Real.floor (real stride * slotW) - 4
                fun doSlots (_, [], im) = im
                  | doSlots (i, lbl :: rest, im) =
                      let
                        val xx = px (real i)
                        val im = xTick (xx, im)
                        val im = if i mod stride = 0
                                 then xLabel (xx, truncateTo labelW lbl, im) else im
                      in doSlots (i + 1, rest, im) end
              in doSlots (0, categories, im) end
          in
            if categorical then drawCategories img
            else foldl doX img (#ticks xFit)
          end

      (* --- axis lines + frame --- *)
      val img =
        if not canPlot then img
        else if not hasAxes then
          R.rect img { x = plotX0, y = plotY0, w = plotW, h = plotH } cBorder
        else
          let
            val img = R.line img { x0 = plotX0, y0 = plotY0, x1 = plotX0, y1 = plotY1 } cAxis
            val img = R.line img { x0 = plotX0, y0 = plotY1, x1 = plotX1, y1 = plotY1 } cAxis
            val img = R.rect img { x = plotX0, y = plotY0, w = plotW, h = plotH } cBorder
          in img end

      (* --- legend layout: one row per series, or per wedge of a pie.  A wedge
         label is cut so that the box takes at most half the panel and the
         percentage stays visible. --- *)
      fun legendRows (_, []) = []
        | legendRows (i, Pie cells :: rest) =
            let
              val n = List.length cells
              fun row (_, []) = []
                | row (j, (lbl, share) :: more) =
                    let
                      val pct = " " ^ fmtNum (100.0 * share, 1) ^ "%"
                      val room = plotW div 2 - 28 - textWidth pct
                    in (wedgeColor (j, n), truncateTo room lbl ^ pct) :: row (j + 1, more) end
            in row (0, pieShares cells) @ legendRows (i + 1, rest) end
        | legendRows (i, s :: rest) =
            (seriesColor i, seriesLabel s) :: legendRows (i + 1, rest)
      val rows = if legend andalso canPlot then legendRows (0, series) else []
      val rowH = 12
      val boxW = maxWidth (map #2 rows) + 22
      val boxH = rowH * List.length rows + 6
      val boxX = Int.max (plotX1 - boxW - 6, plotX0 + 2)
      val boxY = plotY0 + 6

      (* --- the series themselves --- *)

      (* A line breaks at non-finite points; a point with no finite neighbour to
         join is drawn as a dot. *)
      fun drawLine (pts, color, im) =
        let
          fun run ([(x, y)], im) = R.fillCircle im { cx = px x, cy = py y, r = 1 } color
            | run (ps, im) = R.polyline im (map (fn (x, y) => (px x, py y)) ps) color
        in foldl run im (finiteRuns pts) end

      fun drawScatter (pts, color, im) =
        foldl (fn ((x, y), im) =>
                  R.fillCircle im { cx = px x, cy = py y, r = 3 } color)
              im (List.filter finitePt pts)

      (* Series j of the k `Bar` series takes the j-th of k equal parts of the
         middle 0.8 of each slot. *)
      val barCount =
        List.length (List.filter (fn Bar (_ :: _) => true | _ => false) series)
      fun drawBars (j, cells, color, im) =
        let
          val part = 0.8 / real (Int.max (1, barCount))
          fun bar (i, v, im) =
            let
              val left = real i - 0.4
              val x0 = px (left + part * real j)
              val x1 = px (left + part * real (j + 1))
              val yb = py 0.0
              val yv = py v
              val top = Int.min (yb, yv)
              val ht = Int.max (1, Int.abs (yb - yv))
              val w = Int.max (1, x1 - x0)
            in R.fillRect im { x = x0, y = top, w = w, h = ht } color end
          fun loop (_, [], im) = im
            | loop (i, (_, v) :: rest, im) =
                loop (i + 1, rest, if Real.isFinite v then bar (i, v, im) else im)
        in loop (0, cells, im) end

      fun drawHist (samples, color, im) =
        if not (List.exists Real.isFinite samples) then im
        else
          let
            val { nb, counts, edge } = histBins samples
            fun bin (j, im) =
              if j >= nb then im
              else
                let
                  val c = Array.sub (counts, j)
                  val x0 = px (edge j)
                  val x1 = px (edge (j + 1))
                  val yb = py 0.0
                  val yv = py (real c)
                  val top = Int.min (yb, yv)
                  val ht = Int.max (1, Int.abs (yb - yv))
                  val w = Int.max (1, x1 - x0 - 1)
                  val im =
                    if c > 0 then R.fillRect im { x = x0, y = top, w = w, h = ht } color
                    else im
                in bin (j + 1, im) end
          in bin (0, im) end

      (* Area: the line filled down to the y = 0 baseline.  Build a closed
         polygon (baseline at the first x, the projected data points, baseline
         at the last x), fill it, then redraw the top edge crisply.  Like a line, an
         area breaks at non-finite points. *)
      fun drawArea (pts, color, im) =
        let
          val baseY = py 0.0
          fun run (ps, im) =
            let
              val proj = map (fn (x, y) => (px x, py y)) ps
              val xFirst = #1 (hd proj)
              val xLast = #1 (List.last proj)
              val poly = (xFirst, baseY) :: proj @ [(xLast, baseY)]
              val im = R.fillPolygon im poly color
            in R.polyline im proj color end
        in foldl run im (finiteRuns pts) end

      (* Pie: wedges sized by |value|, each filled with its own palette colour.
         A wedge is a triangle fan from the centre through points sampled along
         its arc, filled with the even-odd polygon rule.  A 1-pixel line parts
         neighbouring wedges; their labels are in the legend, and a chart of
         pies only keeps clear of the legend box when at least half the width
         is left beside it. *)
      fun drawPie (cells, im) =
        let
          val shares = map #2 (pieShares cells)
          val n = List.length shares
          val parted = List.length (List.filter (fn s => s > 0.0) shares) > 1
          val right =
            if not hasAxes andalso not (List.null rows)
               andalso 2 * (boxX - plotX0) >= plotW
            then boxX else plotX1
          val cx = (plotX0 + right) div 2
          val cy = (plotY0 + plotY1) div 2
          val radius = Int.max (1, Int.min (right - plotX0, plotH) div 2 - 6)
          val rr = real radius
          val twoPi = 2.0 * Math.pi
          fun rim a = (cx + iround (rr * Math.cos a), cy + iround (rr * Math.sin a))
          fun wedge (startA, sweep, color, im) =
            let
              val segs = Int.max (2, iround (sweep / twoPi * 64.0))
              fun pt k = rim (startA + sweep * real k / real segs)
              val arcPts = List.tabulate (segs + 1, pt)
            in R.fillPolygon im ((cx, cy) :: arcPts) color end
          fun part (startA, im) =
            let val (x, y) = rim startA
            in R.line im { x0 = cx, y0 = cy, x1 = x, y1 = y } cPanel end
          fun loop (_, [], _, starts, im) =
                if parted then foldl part im starts else im
            | loop (j, share :: rest, startA, starts, im) =
                if share <= 0.0 then loop (j + 1, rest, startA, starts, im)
                else
                  let
                    val sweep = share * twoPi
                    val im = wedge (startA, sweep, wedgeColor (j, n), im)
                  in loop (j + 1, rest, startA + sweep, startA :: starts, im) end
        in loop (0, shares, 0.0, [], im) end

      (* i counts all series, b the non-empty `Bar` series before this one *)
      fun drawSeries (i, b, s, im) =
        let val color = seriesColor i in
          case s of
            Line pts    => drawLine (pts, color, im)
          | Scatter pts => drawScatter (pts, color, im)
          | Bar cells   => drawBars (b, cells, color, im)
          | Hist xs     => drawHist (xs, color, im)
          | Area pts    => drawArea (pts, color, im)
          | Pie cells   => drawPie (cells, im)
        end

      val img =
        if not canPlot then img
        else
          let
            fun loop (_, _, [], im) = im
              | loop (i, b, s :: rest, im) =
                  loop (i + 1, case s of Bar (_ :: _) => b + 1 | _ => b,
                        rest, drawSeries (i, b, s, im))
          in loop (0, 0, series, img) end

      (* --- title --- *)
      val img =
        if title = "" then img
        else
          let
            val (tw, _) = F.measure font title
            val tx = plotX0 + (plotW - tw * 2) div 2
            val tx = if tx < 4 then 4 else tx
          in text img (tx, 9) 2 cText title end

      (* --- axis labels --- *)
      val img =
        if xlabel = "" orelse not canPlot then img
        else
          let
            val (lw, _) = F.measure font xlabel
            val lx = plotX0 + (plotW - lw * 2) div 2
            val lx = if lx < 4 then 4 else lx
          in text img (lx, plotY1 + 18) 2 cAxis xlabel end

      val img =
        if ylabel = "" orelse not canPlot then img
        else
          let
            val lh = String.size ylabel * F.height font   (* stacked, scale 1 *)
            val ly = plotY0 + (plotH - lh) div 2
            val ly = if ly < plotY0 then plotY0 else ly
          in vtext img (6, ly) 1 cAxis ylabel end

      (* --- legend --- *)
      val img =
        if List.null rows then img
        else
          let
            val img = R.fillRect img { x = boxX, y = boxY, w = boxW, h = boxH } cPanel
            val img = R.rect img { x = boxX, y = boxY, w = boxW, h = boxH } cBorder
            fun row (_, [], im) = im
              | row (ry, (color, lbl) :: rest, im) =
                  let
                    val im = R.fillRect im { x = boxX + 5, y = ry + 1, w = 10, h = 6 } color
                    val im = text im (boxX + 19, ry) 1 cText lbl
                  in row (ry + rowH, rest, im) end
          in row (boxY + 4, rows, img) end
    in
      img
    end
end
