(* font.sml -- BDF bitmap font parsing and rendering into sml-image.

   See font.sig for the contract.  The parser handles the common BDF subset:
   a header (FONT, SIZE, COMMENT, FONTBOUNDINGBOX, the properties block with
   FONT_ASCENT/DESCENT and DEFAULT_CHAR, font-level SWIDTH/DWIDTH), then a
   series of STARTCHAR..ENDCHAR records each carrying ENCODING, SWIDTH, DWIDTH,
   BBX, and a hex-encoded BITMAP (one hex value per glyph row, leftmost pixel
   in the MSB, each row padded to a whole number of bytes).

   Reference: Adobe, "Glyph Bitmap Distribution Format (BDF) Specification",
   version 2.2 (Technical Note 5005).  Vertical writing metrics (METRICSSET,
   SWIDTH1, DWIDTH1, VVECTOR) are not read. *)

structure Font :> FONT =
struct
  exception Font of string

  structure I = Image

  (* (xoff, yoff) places the bitmap's lower-left corner relative to the pen on
     the baseline, x to the right and y up (the BBX offsets). *)
  type glyph = { w : int, h : int, xoff : int, yoff : int
               , dwidth : int, bits : bool array
               , name : string                  (* STARTCHAR name *)
               , swidth : (int * int) option }  (* SWIDTH, own or font-level *)

  type metrics = { w : int, h : int, xoff : int, yoff : int, advance : int }

  datatype prop = Str of string | Num of int

  type font =
    { height  : int            (* pixel height (ascent + descent) *)
    , ascent  : int            (* pixels from the top of the line to the baseline *)
    , descent : int            (* pixels from the baseline to the bottom *)
    , default : glyph          (* glyph used for missing characters *)
    , glyphs  : glyph option array  (* indexed by codepoint, 0..255 *)
    , high    : (int * glyph) vector  (* encodings >= 256, ascending, distinct *)
    , ndef    : int            (* number of glyphs defined *)
    , nunenc  : int            (* records with a negative encoding *)
    , bbox    : { w : int, h : int, xoff : int, yoff : int }
    , defChar : int option     (* DEFAULT_CHAR as declared *)
    , name    : string         (* FONT *)
    , size    : { point : int, xres : int, yres : int } option
    , comments : string list
    , props   : (string * prop) list }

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

  (* A whole decimal integer in the 32-bit range, or NONE; for fields that
     carry no layout (SIZE, SWIDTH, property values), where a bad value is
     dropped instead of rejecting the font. *)
  fun intOpt s = SOME (toInt "" s) handle Font _ => NONE

  fun dropSpace ss = Substring.dropl Char.isSpace ss

  (* The text of a line after its first word: leading blanks and the word
     removed, then the blanks after the word and at the end of the line. *)
  fun afterWord line =
    Substring.dropr Char.isSpace
      (dropSpace (Substring.dropl (not o Char.isSpace) (dropSpace (Substring.full line))))

  (* A property value (BDF 2.2, "Global Font Information": an integer or a
     string in double quotes, where two quotes inside stand for one). *)
  fun propValue ss =
    if not (Substring.isEmpty ss) andalso Substring.sub (ss, 0) = #"\"" then
      let
        val n = Substring.size ss
        fun go (i, acc) =
          if i >= n then acc                       (* no closing quote *)
          else
            let val c = Substring.sub (ss, i) in
              if c <> #"\"" then go (i + 1, c :: acc)
              else if i + 1 < n andalso Substring.sub (ss, i + 1) = #"\""
              then go (i + 2, c :: acc)
              else acc
            end
      in Str (String.implode (List.rev (go (1, [])))) end
    else
      let val t = Substring.string ss in
        case intOpt t of SOME v => Num v | NONE => Str t
      end

  (* Stable merge sort of (code, glyph) pairs by code. *)
  fun sortByCode (xs : (int * glyph) list) =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (xs as (x :: xt), ys as (y :: yt), acc) =
            if #1 y < #1 x then merge (xs, yt, y :: acc)
            else merge (xt, ys, x :: acc)
      fun split (0, rest, acc) = (List.rev acc, rest)
        | split (_, [], acc) = (List.rev acc, [])
        | split (k, x :: rest, acc) = split (k - 1, rest, x :: acc)
      fun sort ([], _) = []
        | sort ([x], _) = [x]
        | sort (l, len) =
            let
              val half = len div 2
              val (a, b) = split (half, l, [])
            in merge (sort (a, half), sort (b, len - half), []) end
    in sort (xs, List.length xs) end

  (* --- parser --- *)

  fun parseBdf text =
    let
      val lines = Vector.fromList (map stripCR (String.fields (fn c => c = #"\n") text))
      val n = Vector.length lines
      fun lineAt i = Vector.sub (lines, i)

      val bboxW = ref 0
      val bboxH = ref 0
      val bboxX = ref 0
      val bboxY = ref 0
      val sawBbox = ref false
      (* union of the glyph boxes, for fonts without a FONTBOUNDINGBOX *)
      val ink = ref (NONE : (int * int * int * int) option)
      val fontSwidth = ref (NONE : (int * int) option)
      val fontName = ref ""
      val fontSize = ref (NONE : { point : int, xres : int, yres : int } option)
      val comments = ref ([] : string list)          (* newest first *)
      val props = ref ([] : (string * prop) list)    (* newest first *)
      val inProps = ref false
      val highGlyphs = ref ([] : (int * glyph) list) (* newest first *)
      val unencoded = ref 0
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
      fun makeGlyph (w, h, xoff, yoff, dwidth, hexRows, name, swidth) =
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
          { w = w, h = h, xoff = xoff, yoff = yoff, dwidth = dwidth, bits = bits
          , name = name, swidth = swidth }
        end

      (* Parse one STARTCHAR..ENDCHAR block beginning at line i; return the
         index just past ENDCHAR. *)
      fun parseChar (i, name) =
        let
          val enc = ref ~1
          val sw = ref (!fontSwidth)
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
              val g = makeGlyph (!bw, !bh, !bx, !by, dwidth, hexRows, name, !sw)
              val (x0, y0, x1, y1) = (!bx, !by, !bx + !bw, !by + !bh)
            in
              records := !records + 1;
              if isNew (!enc) then count := !count + 1 else ();
              topmost := Int.max (!topmost, !by + !bh);
              ink := (case !ink of
                          NONE => SOME (x0, y0, x1, y1)
                        | SOME (a, b, c, d) =>
                            SOME (Int.min (a, x0), Int.min (b, y0),
                                  Int.max (c, x1), Int.max (d, y1)));
              if !enc < 0 then unencoded := !unencoded + 1
              else if !enc < 256 then Array.update (glyphArr, !enc, SOME g)
              else highGlyphs := (!enc, g) :: !highGlyphs;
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
                           | "SWIDTH" =>
                               ( (case map intOpt rest of
                                      SOME p :: SOME q :: _ => sw := SOME (p, q)
                                    | _ => ())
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

      (* Inside STARTPROPERTIES..ENDPROPERTIES every line is also recorded as
         a property.  The keywords below keep their meaning there (and, as
         before, outside the block too). *)
      fun noteProperty (i, kw) =
        if !inProps andalso kw <> "STARTCHAR" andalso kw <> "ENDPROPERTIES"
           andalso kw <> "STARTPROPERTIES" andalso kw <> "COMMENT"
        then props := (kw, propValue (afterWord (lineAt i))) :: !props
        else ()

      fun parse i =
        if i >= n then ()
        else (case toks (lineAt i) of
                  [] => parse (i + 1)
                | (kw :: rest) =>
                   (noteProperty (i, kw);
                    case kw of
                         "STARTFONT" => (sawStartFont := true; parse (i + 1))
                       | "FONT" =>
                           ( if !inProps then ()
                             else fontName := Substring.string (afterWord (lineAt i))
                           ; parse (i + 1) )
                       | "SIZE" =>
                           ( (case map intOpt rest of
                                  SOME p :: SOME xr :: SOME yr :: _ =>
                                    if !inProps then ()
                                    else fontSize := SOME { point = p, xres = xr, yres = yr }
                                | _ => ())
                           ; parse (i + 1) )
                       | "COMMENT" =>
                           ( comments := Substring.string (afterWord (lineAt i)) :: !comments
                           ; parse (i + 1) )
                       | "STARTPROPERTIES" => (inProps := true; parse (i + 1))
                       | "ENDPROPERTIES" => (inProps := false; parse (i + 1))
                       | "SWIDTH" =>
                           ( (case map intOpt rest of
                                  SOME a :: SOME b :: _ =>
                                    if !inProps then () else fontSwidth := SOME (a, b)
                                | _ => ())
                           ; parse (i + 1) )
                       | "FONTBOUNDINGBOX" =>
                           (case rest of
                                (w :: h :: offsets) =>
                                  ( bboxW := toSize "FONTBOUNDINGBOX" w
                                  ; bboxH := toSize "FONTBOUNDINGBOX" h
                                  ; sawBbox := true
                                  ; (case offsets of
                                         xo :: y :: _ =>
                                           ( bboxY := toMetric "FONTBOUNDINGBOX" y
                                             (* the x offset was never checked;
                                                an unreadable one reads as 0 *)
                                           ; bboxX := (toMetric "FONTBOUNDINGBOX" xo
                                                       handle Font _ => 0) )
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
                       | "STARTCHAR" =>
                           ( inProps := false
                           ; parse (parseChar (i + 1, Substring.string (afterWord (lineAt i)))) )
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
        , bits = Array.array (!bboxW * !bboxH, false)
        , name = "", swidth = NONE }

      val default =
        case pick (!defaultChar) of
            SOME g => g
          | NONE => (case pick (Char.ord #"?") of
                         SOME g => g
                       | NONE => blank ())
      val descentPx =
        if !ascent >= 0 then !descent
        else if !bboxH > 0 then ~ (!bboxY) else 0

      val bbox =
        if !sawBbox
        then { w = !bboxW, h = !bboxH, xoff = !bboxX, yoff = !bboxY }
        else (case !ink of
                  NONE => { w = 0, h = 0, xoff = 0, yoff = 0 }
                | SOME (x0, y0, x1, y1) =>
                    { w = x1 - x0, h = y1 - y0, xoff = x0, yoff = y0 })

      (* `highGlyphs` is newest first and the sort is stable, so the first
         entry of each run of equal codes is the last record in the file. *)
      fun distinctAcc ([], acc) = List.rev acc
        | distinctAcc ((a as (c, _)) :: rest, acc) =
            (case acc of
                 (c', _) :: _ => if c = c' then distinctAcc (rest, acc)
                                 else distinctAcc (rest, a :: acc)
               | [] => distinctAcc (rest, [a]))
      val high = Vector.fromList (distinctAcc (sortByCode (!highGlyphs), []))
    in
      { height = pixHeight, ascent = baseline, descent = descentPx
      , default = default, glyphs = glyphArr, high = high
      , ndef = !count, nunenc = !unencoded, bbox = bbox
      , defChar = if !defaultChar >= 0 then SOME (!defaultChar) else NONE
      , name = !fontName, size = !fontSize
      , comments = List.rev (!comments), props = List.rev (!props) }
    end

  (* --- lookup --- *)

  (* The glyph defined for a code point, without fallback. *)
  fun find (f : font) code =
    if code < 0 then NONE
    else if code < 256 then Array.sub (#glyphs f, code)
    else
      let
        val v = #high f
        fun go (lo, hi) =                    (* search lo <= i < hi *)
          if lo >= hi then NONE
          else
            let
              val mid = lo + (hi - lo) div 2
              val (c, g) = Vector.sub (v, mid)
            in
              if c = code then SOME g
              else if c < code then go (mid + 1, hi)
              else go (lo, mid)
            end
      in go (0, Vector.length v) end

  fun lookupAt (f : font) code =
    case find f code of SOME g => g | NONE => #default f

  fun lookup f ch = lookupAt f (Char.ord ch)

  fun copyBits ({ w, h, bits, ... } : glyph) =
    { w = w, h = h, bits = Array.tabulate (Array.length bits, fn i => Array.sub (bits, i)) }

  fun metricsOf ({ w, h, xoff, yoff, dwidth, ... } : glyph) : metrics =
    { w = w, h = h, xoff = xoff, yoff = yoff, advance = dwidth }

  fun glyph f ch = copyBits (lookup f ch)

  fun height (f : font) = #height f
  fun numGlyphs (f : font) = #ndef f
  fun advance f ch = #dwidth (lookup f ch)

  fun ascent (f : font) = #ascent f
  fun descent (f : font) = #descent f
  fun boundingBox (f : font) = #bbox f
  fun defaultChar (f : font) = #defChar f
  fun hasGlyph f ch = isSome (find f (Char.ord ch))
  fun glyphMetrics f ch = metricsOf (lookup f ch)

  fun glyphAt f code = Option.map copyBits (find f code)
  fun glyphMetricsAt f code = Option.map metricsOf (find f code)
  fun hasGlyphAt f code = isSome (find f code)
  fun advanceAt f code = #dwidth (lookupAt f code)
  fun numUnencoded (f : font) = #nunenc f

  fun codePoints (f : font) =
    let
      val highCodes = Vector.foldr (fn ((c, _), acc) => c :: acc) [] (#high f)
      fun low (i, acc) =
        if i < 0 then acc
        else low (i - 1, if isSome (Array.sub (#glyphs f, i)) then i :: acc else acc)
    in low (255, highCodes) end

  fun name (f : font) = #name f
  fun size (f : font) = #size f
  fun comments (f : font) = #comments f
  fun properties (f : font) = #props f
  fun property (f : font) key =
    List.foldl (fn ((k, v), acc) => if k = key then SOME v else acc) NONE (#props f)
  fun glyphName f code = Option.map (fn (g : glyph) => #name g) (find f code)
  fun scalableWidthAt f code =
    case find f code of SOME g => #swidth g | NONE => NONE

  (* --- UTF-8 ---

     Well-formed sequences are exactly those of the Unicode Standard, table 3-7
     ("Well-Formed UTF-8 Byte Sequences"); anything else yields U+FFFD once per
     maximal subpart (section 3.9, "U+FFFD Substitution of Maximal Subparts"):
     the longest prefix of a well-formed sequence, or a single byte. *)

  val replacement = 0xFFFD

  fun decodeUtf8 s =
    let
      val n = String.size s
      fun byte i = Char.ord (String.sub (s, i))
      (* `need` more continuation bytes, the next one in lo..hi; `acc` holds
         the bits so far. *)
      fun cont (i, need, lo, hi, acc, out) =
        if need = 0 then start (i, acc :: out)
        else if i >= n then start (i, replacement :: out)
        else
          let val b = byte i in
            if b < lo orelse b > hi then start (i, replacement :: out)
            else cont (i + 1, need - 1, 0x80, 0xBF, acc * 64 + (b - 0x80), out)
          end
      and start (i, out) =
        if i >= n then List.rev out
        else
          let val b = byte i in
            if b < 0x80 then start (i + 1, b :: out)
            else if b < 0xC2 then start (i + 1, replacement :: out)
            else if b < 0xE0 then cont (i + 1, 1, 0x80, 0xBF, b - 0xC0, out)
            else if b = 0xE0 then cont (i + 1, 2, 0xA0, 0xBF, 0, out)
            else if b = 0xED then cont (i + 1, 2, 0x80, 0x9F, 0xD, out)
            else if b < 0xF0 then cont (i + 1, 2, 0x80, 0xBF, b - 0xE0, out)
            else if b = 0xF0 then cont (i + 1, 3, 0x90, 0xBF, 0, out)
            else if b < 0xF4 then cont (i + 1, 3, 0x80, 0xBF, b - 0xF0, out)
            else if b = 0xF4 then cont (i + 1, 3, 0x80, 0x8F, 4, out)
            else start (i + 1, replacement :: out)
          end
    in start (0, []) end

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

  fun measureCodePoints _ [] = (0, 0)
    | measureCodePoints f codes =
        let
          (* (widest finished line, current line, lines so far) *)
          fun go ([], best, cur, lines) = (Int.max (best, cur), lines * height f)
            | go (c :: rest, best, cur, lines) =
                if c = 10 then go (rest, Int.max (best, cur), 0, lines + 1)
                else go (rest, best, cur + advanceAt f c, lines)
        in go (codes, 0, 0, 1) end

  fun measureUtf8 f s = measureCodePoints f (decodeUtf8 s)

  (* --- drawing --- *)

  type options = { x : int, y : int, scale : int, color : I.rgba8
                 , background : I.rgba8 option, blend : bool }

  fun storeAt (arr, off) ({ r, g, b, a } : I.rgba8) =
    ( Word8Array.update (arr, off, r)
    ; Word8Array.update (arr, off + 1, g)
    ; Word8Array.update (arr, off + 2, b)
    ; Word8Array.update (arr, off + 3, a) )

  (* Source-over of one straight-alpha colour onto the pixel at byte offset
     `off`, rounded to nearest; the formula documented for sml-raster's
     `blendPixel` (see font.sig).  The largest intermediate is
     255 * 255 * 255 + 255 * 255 * 255 div 2, well inside 32 bits. *)
  fun blendAt (arr, off) ({ r, g, b, a } : I.rgba8) =
    if a = 0w0 then ()
    else
      let
        val sa = Word8.toInt a
        val ws = 255 * sa
        val wd = Word8.toInt (Word8Array.sub (arr, off + 3)) * (255 - sa)
        val ao = ws + wd
        fun comp (i, sv) =
          Word8Array.update (arr, off + i,
            Word8.fromInt ((Word8.toInt sv * ws
                            + Word8.toInt (Word8Array.sub (arr, off + i)) * wd
                            + ao div 2) div ao))
      in
        comp (0, r); comp (1, g); comp (2, b);
        Word8Array.update (arr, off + 3, Word8.fromInt ((ao + 127) div 255))
      end

  (* Draw the `n` code points `codeAt 0 .. codeAt (n - 1)` into the RGBA8
     buffer `arr` of an `iw` x `ih` image. *)
  fun render (iw, ih, arr) ({ x, y, scale, color, background, blend } : options)
             (f : font) (n, codeAt : int -> int) =
    let
      (* Positions are LargeInt: x, y and scale are arbitrary ints, so sums and
         products of them may not fit the default int. *)
      val big = LargeInt.fromInt
      val sc = big (if scale < 1 then 1 else scale)

      fun put c = if blend then (fn off => blendAt (arr, off) c)
                  else (fn off => storeAt (arr, off) c)
      val ink = put color

      fun clamp limit v =
        if v <= 0 then 0 else if v >= big limit then limit else LargeInt.toInt v

      (* Apply `pen` to pixels x0 <= px < x1, y0 <= py < y1, all inside the
         image. *)
      fun paint pen (x0, x1, y0, y1) =
        let
          fun row py =
            if py >= y1 then ()
            else
              let
                fun go px =
                  if px >= x1 then ()
                  else (pen (4 * (py * iw + px)); go (px + 1))
              in go x0; row (py + 1) end
        in row y0 end

      (* The part of the box [left, left + w) x [top, top + h) inside the
         image. *)
      fun box pen (left, top, w, h) =
        let
          val x0 = clamp iw left and x1 = clamp iw (left + w)
          val y0 = clamp ih top and y1 = clamp ih (top + h)
        in
          if x0 < x1 andalso y0 < y1 then paint pen (x0, x1, y0, y1) else ()
        end

      fun drawGlyph (penx, peny, g : glyph) =
        let
          val w = #w g and h = #h g and bits = #bits g
          val left = penx + big (#xoff g) * sc
          val top = peny + big (#ascent f - #yoff g - h) * sc
          fun rows r =
            if r >= h then ()
            else
              let
                val rowTop = top + big r * sc
                val y0 = clamp ih rowTop and y1 = clamp ih (rowTop + sc)
                fun cols c =
                  if c >= w then ()
                  else
                    ( if Array.sub (bits, r * w + c) then
                        let
                          val colLeft = left + big c * sc
                          val x0 = clamp iw colLeft and x1 = clamp iw (colLeft + sc)
                        in paint ink (x0, x1, y0, y1) end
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

      (* Call `each` with the pen position and glyph of every drawn code. *)
      fun walk each =
        let
          fun run (i, penx, peny) =
            if i >= n then ()
            else
              let val code = codeAt i in
                if code = 10 then run (i + 1, big x, peny + big (#height f) * sc)
                else
                  let val g = lookupAt f code in
                    each (penx, peny, g);
                    run (i + 1, penx + big (#dwidth g) * sc, peny)
                  end
              end
        in run (0, big x, big y) end

      val () =
        case background of
            NONE => ()
          | SOME bg =>
              let val pen = put bg in
                walk (fn (penx, peny, g : glyph) =>
                        box pen (penx, peny, big (#dwidth g) * sc, big (#height f) * sc))
              end
    in
      walk drawGlyph
    end

  fun ofString s = (String.size s, fn i => Char.ord (String.sub (s, i)))
  fun ofList codes =
    let val v = Vector.fromList codes in (Vector.length v, fn i => Vector.sub (v, i)) end

  fun plain ({ x, y, scale, color } : { x : int, y : int, scale : int, color : I.rgba8 })
      : options =
    { x = x, y = y, scale = scale, color = color, background = NONE, blend = false }

  (* Run `draw` on a mutable copy of the image's pixels. *)
  fun onCopy (img : I.image) draw : I.image =
    let
      val iw = #width img
      val ih = #height img
      val idata = #data img
      val arr = Word8Array.array (Word8Vector.length idata, 0w0)
      val () = Word8Array.copyVec { src = idata, dst = arr, di = 0 }
      val () = draw (iw, ih, arr)
    in
      { width = iw, height = ih, data = Word8Array.vector arr }
    end

  fun drawTextWith img opts f text =
    onCopy img (fn target => render target opts f (ofString text))

  fun drawCodePointsWith img opts f codes =
    onCopy img (fn target => render target opts f (ofList codes))

  fun drawText img at f text = drawTextWith img (plain at) f text
  fun drawCodePoints img at f codes = drawCodePointsWith img (plain at) f codes
  fun drawUtf8 img at f text = drawCodePoints img at f (decodeUtf8 text)

  fun drawTexts img items f =
    onCopy img (fn target =>
      List.app (fn { x, y, scale, color, text } =>
                  render target (plain { x = x, y = y, scale = scale, color = color })
                         f (ofString text))
               items)

  fun drawTextInto { width, height, data } at f text =
    if width < 0 orelse height < 0
       orelse LargeInt.fromInt (Word8Array.length data)
              <> 4 * LargeInt.fromInt width * LargeInt.fromInt height
    then raise Font "drawTextInto: data is not 4 * width * height bytes"
    else render (width, height, data) (plain at) f (ofString text)
end
