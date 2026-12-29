(* font.sml -- BDF bitmap font parsing and rendering into sml-image.

   See font.sig for the contract.  The parser handles the common BDF subset:
   a header (FONTBOUNDINGBOX, FONT_ASCENT/DESCENT, DEFAULT_CHAR), then a series
   of STARTCHAR..ENDCHAR records each carrying ENCODING, DWIDTH, BBX, and a
   hex-encoded BITMAP (one hex value per glyph row, leftmost pixel in the MSB,
   each row padded to a whole number of bytes). *)

structure Font :> FONT =
struct
  exception Font of string

  structure I = Image

  (* (xoff, yoff) places the bitmap's lower-left corner relative to the pen on
     the baseline, x to the right and y up (the BBX offsets). *)
  type glyph = { w : int, h : int, xoff : int, yoff : int
               , dwidth : int, bits : bool array }

  type font =
    { height  : int            (* pixel height (ascent + descent) *)
    , ascent  : int            (* pixels from the top of the line to the baseline *)
    , default : glyph          (* glyph used for missing characters *)
    , glyphs  : glyph option array  (* indexed by codepoint, 0..255 *)
    , ndef    : int }          (* number of glyphs defined *)

  (* --- small helpers --- *)

  (* A whole decimal integer with an optional sign; anything else raises
     `Font`.  Parsed via IntInf and bounded to the fixed 32-bit range so the
     result is identical on MLton (default 32-bit int) and Poly/ML (63-bit
     int): an oversized field raises `Font` rather than raising Overflow on
     MLton / silently accepting a huge value on Poly/ML. *)
  fun toInt what s =
    let
      fun bad () = raise Font ("expected integer in " ^ what ^ ": " ^ s)
      val signed = String.size s > 0
                   andalso (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"+")
      val digits = if signed then String.extract (s, 1, NONE) else s
    in
      if digits = "" orelse not (CharVector.all Char.isDigit digits) then bad ()
      else
        case IntInf.fromString s of
            SOME n =>
              if n >= ~2147483648 andalso n <= 2147483647
              then IntInf.toInt n
              else bad ()
          | NONE => bad ()
    end

  (* Metrics (sizes, offsets, advances) are capped at this magnitude, so their
     products and sums below fit a 32-bit int and a bogus bounding box cannot
     demand a huge bitmap.  Real BDF metrics are all far smaller. *)
  val maxMetric = 4096

  fun toMetric what s =
    let val n = toInt what s in
      if n >= ~maxMetric andalso n <= maxMetric then n
      else raise Font ("out of range in " ^ what ^ ": " ^ s)
    end

  fun toSize what s =
    let val n = toMetric what s in
      if n >= 0 then n else raise Font ("negative size in " ^ what ^ ": " ^ s)
    end

  (* The first argument of a keyword line. *)
  fun arg _ (x :: _) = x
    | arg what [] = raise Font ("missing value for " ^ what)

  fun hexDigit c =
    if Char.isDigit c then Char.ord c - Char.ord #"0"
    else if c >= #"A" andalso c <= #"F" then Char.ord c - Char.ord #"A" + 10
    else if c >= #"a" andalso c <= #"f" then Char.ord c - Char.ord #"a" + 10
    else raise Font ("bad hex in BITMAP: " ^ str c)

  (* Is bit `k` of a hex digit set, k = 0 being the most significant? *)
  fun nibbleBit (d, k) =
    (d div (case k of 0 => 8 | 1 => 4 | 2 => 2 | _ => 1)) mod 2 = 1

  fun stripCR s =
    let val n = String.size s in
      if n > 0 andalso String.sub (s, n - 1) = #"\r"
      then String.substring (s, 0, n - 1) else s
    end

  fun toks line = String.tokens Char.isSpace line

  (* --- parser --- *)

  fun parseBdf text =
    let
      val lines = Vector.fromList (map stripCR (String.fields (fn c => c = #"\n") text))
      val n = Vector.length lines
      fun lineAt i = Vector.sub (lines, i)

      val bboxW = ref 0
      val bboxH = ref 0
      val bboxY = ref 0
      val topmost = ref 0                    (* highest glyph top seen *)
      val fontDwidth = ref (NONE : int option)
      val declared = ref (NONE : int option)       (* CHARS *)
      val ascent = ref ~1
      val descent = ref 0
      val defaultChar = ref ~1
      val sawStartFont = ref false
      val glyphArr = Array.array (256, NONE : glyph option)
      val records = ref 0                    (* STARTCHAR records read *)
      val count = ref 0                      (* distinct glyphs among them *)

      (* Encodings outside 0..255 are only remembered, to count each once. *)
      val others = Array.array (1024, [] : int list)
      fun isNew enc =
        if enc < 0 then true                 (* -1: not encoded *)
        else if enc < 256 then not (isSome (Array.sub (glyphArr, enc)))
        else
          let
            val b = enc mod 1024
            val seen = Array.sub (others, b)
          in
            if List.exists (fn e => e = enc) seen then false
            else (Array.update (others, b, enc :: seen); true)
          end

      (* Build a glyph record from its BBX and hex rows.  Each row is read digit
         by digit from the left; digits past the padded width are ignored. *)
      fun makeGlyph (w, h, xoff, yoff, dwidth, hexRows) =
        let
          val numDigits = (w + 7) div 8 * 2
          val bits = Array.array (w * h, false)
          fun setRow (r, row) =
            let
              val digits = Vector.tabulate (String.size row, fn i => hexDigit (String.sub (row, i)))
              val () = if Vector.length digits < numDigits
                       then raise Font ("short BITMAP row: " ^ row) else ()
              fun col c =
                if c >= w then ()
                else ( if nibbleBit (Vector.sub (digits, c div 4), c mod 4)
                       then Array.update (bits, r * w + c, true) else ()
                     ; col (c + 1) )
            in col 0 end
          fun rows (_, []) = ()
            | rows (r, v :: rest) = (setRow (r, v); rows (r + 1, rest))
        in
          rows (0, hexRows);
          { w = w, h = h, xoff = xoff, yoff = yoff, dwidth = dwidth, bits = bits }
        end

      (* Parse one STARTCHAR..ENDCHAR block beginning at line i; return the
         index just past ENDCHAR. *)
      fun parseChar i =
        let
          val enc = ref ~1
          val dwx = ref (!fontDwidth)
          val bw = ref 0
          val bh = ref 0
          val bx = ref 0
          val by = ref 0

          fun finish (i, hexRows) =
            let
              val dwidth = case !dwx of
                               SOME d => d
                             | NONE => raise Font "glyph without DWIDTH"
              val g = makeGlyph (!bw, !bh, !bx, !by, dwidth, hexRows)
            in
              records := !records + 1;
              if isNew (!enc) then count := !count + 1 else ();
              topmost := Int.max (!topmost, !by + !bh);
              if !enc >= 0 andalso !enc < 256
              then Array.update (glyphArr, !enc, SOME g) else ();
              i
            end

          (* read exactly !bh hex lines, then expect ENDCHAR *)
          fun readBits (i, k, acc) =
            if i >= n then raise Font "unterminated BITMAP"
            else if k >= !bh then
              (case toks (lineAt i) of
                   ("ENDCHAR" :: _) => finish (i + 1, List.rev acc)
                 | _ => raise Font "expected ENDCHAR after BITMAP")
            else (case toks (lineAt i) of
                      [] => readBits (i + 1, k, acc)
                    | (hx :: _) => readBits (i + 1, k + 1, hx :: acc))

          fun go i =
            if i >= n then raise Font "unterminated STARTCHAR"
            else (case toks (lineAt i) of
                      [] => go (i + 1)
                    | (kw :: rest) =>
                        (case kw of
                             "ENCODING" =>
                               (enc := toInt "ENCODING" (arg "ENCODING" rest); go (i + 1))
                           | "DWIDTH" =>
                               ( dwx := SOME (toMetric "DWIDTH" (arg "DWIDTH" rest))
                               ; go (i + 1) )
                           | "BBX" =>
                               (case rest of
                                    (w :: h :: offsets) =>
                                      ( bw := toSize "BBX" w
                                      ; bh := toSize "BBX" h
                                      ; (case offsets of
                                             [] => ()
                                           | x :: y :: _ => ( bx := toMetric "BBX" x
                                                            ; by := toMetric "BBX" y )
                                           | _ => raise Font "malformed BBX")
                                      ; go (i + 1) )
                                  | _ => raise Font "malformed BBX")
                           | "BITMAP" => readBits (i + 1, 0, [])
                           | "ENDCHAR" => finish (i + 1, [])
                           | "STARTCHAR" => raise Font "STARTCHAR before ENDCHAR"
                           | _ => go (i + 1)))
        in
          go i
        end

      fun parse i =
        if i >= n then ()
        else (case toks (lineAt i) of
                  [] => parse (i + 1)
                | (kw :: rest) =>
                    (case kw of
                         "STARTFONT" => (sawStartFont := true; parse (i + 1))
                       | "FONTBOUNDINGBOX" =>
                           (case rest of
                                (w :: h :: offsets) =>
                                  ( bboxW := toSize "FONTBOUNDINGBOX" w
                                  ; bboxH := toSize "FONTBOUNDINGBOX" h
                                  ; (case offsets of
                                         _ :: y :: _ => bboxY := toMetric "FONTBOUNDINGBOX" y
                                       | _ => ())
                                  ; parse (i + 1) )
                              | _ => raise Font "malformed FONTBOUNDINGBOX")
                       | "FONT_ASCENT" =>
                           ( ascent := toMetric "FONT_ASCENT" (arg "FONT_ASCENT" rest)
                           ; parse (i + 1) )
                       | "FONT_DESCENT" =>
                           ( descent := toMetric "FONT_DESCENT" (arg "FONT_DESCENT" rest)
                           ; parse (i + 1) )
                       | "DEFAULT_CHAR" =>
                           ( defaultChar := toInt "DEFAULT_CHAR" (arg "DEFAULT_CHAR" rest)
                           ; parse (i + 1) )
                       | "DWIDTH" =>        (* default for glyphs without one *)
                           ( fontDwidth := SOME (toMetric "DWIDTH" (arg "DWIDTH" rest))
                           ; parse (i + 1) )
                       | "CHARS" =>
                           ( declared := SOME (toInt "CHARS" (arg "CHARS" rest))
                           ; parse (i + 1) )
                       | "STARTCHAR" => parse (parseChar (i + 1))
                       | _ => parse (i + 1)))

      val () = parse 0

      val () =
        if not (!sawStartFont) then raise Font "missing STARTFONT"
        else if !records = 0 then raise Font "no glyphs defined"
        else
          case !declared of
              SOME c => if c = !records then ()
                        else raise Font ("CHARS is " ^ Int.toString c ^ " but "
                                         ^ Int.toString (!records) ^ " glyphs follow")
            | NONE => ()

      val pixHeight =
        if !ascent >= 0 then !ascent + !descent
        else if !bboxH > 0 then !bboxH else 0

      (* Baseline position: FONT_ASCENT, else the top of the bounding box, else
         (no bounding box either) the top of the tallest glyph. *)
      val baseline =
        if !ascent >= 0 then !ascent
        else if !bboxH > 0 then !bboxH + !bboxY
        else !topmost

      fun pick code =
        if code >= 0 andalso code < 256 then Array.sub (glyphArr, code) else NONE

      fun blank () =
        { w = !bboxW, h = !bboxH, xoff = 0, yoff = 0
        , dwidth = Int.max (!bboxW, 1)
        , bits = Array.array (!bboxW * !bboxH, false) }

      val default =
        case pick (!defaultChar) of
            SOME g => g
          | NONE => (case pick (Char.ord #"?") of
                         SOME g => g
                       | NONE => blank ())
    in
      { height = pixHeight, ascent = baseline, default = default, glyphs = glyphArr, ndef = !count }
    end

  (* --- lookup --- *)

  fun lookup (f : font) ch =
    let val code = Char.ord ch in
      if code >= 0 andalso code < 256 then
        (case Array.sub (#glyphs f, code) of
             SOME g => g
           | NONE => #default f)
      else #default f
    end

  fun glyph f ch =
    let
      val g = lookup f ch
      val src = #bits g
      val bits = Array.tabulate (Array.length src, fn i => Array.sub (src, i))
    in
      { w = #w g, h = #h g, bits = bits }
    end

  fun height (f : font) = #height f
  fun numGlyphs (f : font) = #ndef f
  fun advance f ch = #dwidth (lookup f ch)

  (* --- measure --- *)

  fun measure f s =
    if s = "" then (0, 0)
    else
      let
        val lns = String.fields (fn c => c = #"\n") s
        fun lineWidth l = CharVector.foldl (fn (c, acc) => acc + advance f c) 0 l
        val w = List.foldl (fn (l, m) => Int.max (m, lineWidth l)) 0 lns
        val h = (List.length lns) * (height f)
      in
        (w, h)
      end

  (* --- drawText --- *)

  fun drawText (img : I.image)
               ({ x, y, scale, color }
                  : { x : int, y : int, scale : int, color : I.rgba8 })
               (f : font) text =
    let
      val iw = #width img
      val ih = #height img
      val idata = #data img
      val arr = Word8Array.array (Word8Vector.length idata, 0w0)
      val () = Word8Array.copyVec { src = idata, dst = arr, di = 0 }

      val cr = #r color
      val cg = #g color
      val cb = #b color
      val ca = #a color
      (* Positions are LargeInt: x, y and scale are arbitrary ints, so sums and
         products of them may not fit the default int. *)
      val big = LargeInt.fromInt
      val sc = big (if scale < 1 then 1 else scale)

      (* The part of the k-th `sc`-pixel cell from `origin` inside [0, limit),
         as a half-open range. *)
      fun span (origin, k, limit) =
        let
          val a = origin + big k * sc
          fun clamp v =
            if v <= 0 then 0 else if v >= big limit then limit else LargeInt.toInt v
        in (clamp a, clamp (a + sc)) end

      (* Paint pixels x0 <= px < x1, y0 <= py < y1, all inside the image. *)
      fun paint (x0, x1, y0, y1) =
        let
          fun row py =
            if py >= y1 then ()
            else
              let
                fun go px =
                  if px >= x1 then ()
                  else
                    let val off = 4 * (py * iw + px) in
                      Word8Array.update (arr, off, cr);
                      Word8Array.update (arr, off + 1, cg);
                      Word8Array.update (arr, off + 2, cb);
                      Word8Array.update (arr, off + 3, ca);
                      go (px + 1)
                    end
              in go x0; row (py + 1) end
        in row y0 end

      fun drawGlyph (penx, peny, g : glyph) =
        let
          val w = #w g and h = #h g and bits = #bits g
          val left = penx + big (#xoff g) * sc
          val top = peny + big (#ascent f - #yoff g - h) * sc
          fun rows r =
            if r >= h then ()
            else
              let
                val (y0, y1) = span (top, r, ih)
                fun cols c =
                  if c >= w then ()
                  else
                    ( if Array.sub (bits, r * w + c) then
                        let val (x0, x1) = span (left, c, iw)
                        in paint (x0, x1, y0, y1) end
                      else ()
                    ; cols (c + 1) )
              in
                if y0 < y1 then cols 0 else ();
                rows (r + 1)
              end
        in
          if left >= big iw orelse top >= big ih
             orelse left + big w * sc <= 0 orelse top + big h * sc <= 0
          then ()                            (* wholly outside the image *)
          else rows 0
        end

      fun run (i, penx, peny) =
        if i >= String.size text then ()
        else
          let val ch = String.sub (text, i) in
            if ch = #"\n" then run (i + 1, big x, peny + big (height f) * sc)
            else
              let val g = lookup f ch in
                drawGlyph (penx, peny, g);
                run (i + 1, penx + big (#dwidth g) * sc, peny)
              end
          end

      val () = run (0, big x, big y)
    in
      { width = iw, height = ih, data = Word8Array.vector arr }
    end
end
