(* font.sig

   Pure-Standard-ML bitmap font rendering for the sml-image RGBA8 raster.

   A `font` is parsed from a BDF (Glyph Bitmap Distribution Format) source: the
   subset of BDF emitted by real bitmap fonts (per-glyph BBX, DWIDTH, and a
   hex-encoded BITMAP block).  Each glyph is an immutable on/off bitmap plus an
   advance width; rendering scales each glyph pixel into a `scale`x`scale`
   opaque block and writes it into a copy of the destination image (the input
   image is never mutated).

   Beyond the byte-string core (`parseBdf`, `glyph`, `drawText`, `measure`)
   the signature exposes the font's metrics, its header and properties, glyphs
   by code point (any ENCODING, not only 0..255), UTF-8 text, batched and
   in-place drawing, and drawing with a background and alpha blending.  The
   format reference is Adobe's "Glyph Bitmap Distribution Format (BDF)
   Specification", version 2.2 (Adobe Technical Note 5005).

   Everything here is deterministic: parsing, glyph lookup, measuring, and
   drawing all produce byte-identical results under MLton and Poly/ML.
   Malformed BDF input raises `Font`, and so does a size, offset or advance
   beyond 4096 pixels; lookup and drawing accept any argument (only
   `drawTextInto` checks its buffer, and raises `Font` for a wrong one). *)

signature FONT =
sig
  exception Font of string

  type font

  (* Parse a BDF font from its full text.  Raises `Font` on malformed input. *)
  val parseBdf : string -> font

  (* The glyph for a character as a row-major on/off bitmap: `bits` has length
     `w * h`, indexed `row * w + col`, top-left origin.  Characters with no
     glyph fall back to the font's default glyph (BDF DEFAULT_CHAR, else '?',
     else a blank cell of the font's bounding-box size). *)
  val glyph : font -> char -> { w : int, h : int, bits : bool array }

  (* Draw `text` into a copy of `img` with the glyph origin (top-left of the
     first glyph cell) at (x, y).  The baseline is FONT_ASCENT pixels below the
     top of the cell and each bitmap is placed by its BBX offsets.  Each on-pixel becomes a `scale`x`scale`
     opaque block of `color`; off-pixels are left untouched.  Drawing is clipped
     to the image bounds, so off-screen text is safe.  Newlines ('\n') move to
     the next line (advancing y by the font height) and reset x.  Advancing uses
     each glyph's BDF DWIDTH. *)
  val drawText :
       Image.image
    -> { x : int, y : int, scale : int, color : Image.rgba8 }
    -> font
    -> string
    -> Image.image

  (* Pixel extent (width, height) of `text` at scale 1: width is the sum of the
     glyph advances (the max line width when `text` spans multiple lines), and
     height is the font's pixel height times the number of lines.  The empty
     string measures (0, 0). *)
  val measure : font -> string -> int * int

  (* --- extras (stable, used by sml-plot and the demos) --- *)

  (* Font vertical extent in pixels (FONTBOUNDINGBOX height / ascent+descent). *)
  val height : font -> int

  (* Advance width in pixels of a single character (BDF DWIDTH). *)
  val advance : font -> char -> int

  (* Number of glyphs defined in the font; a repeated encoding counts once and
     every unencoded glyph (ENCODING -1) counts. *)
  val numGlyphs : font -> int

  (* --- metrics --- *)

  type metrics = { w : int, h : int, xoff : int, yoff : int, advance : int }

  (* Pixels from the top of a line to the baseline: FONT_ASCENT when it is
     given and not negative, else the top of FONTBOUNDINGBOX (height plus y
     offset) when its height is positive, else the top of the tallest glyph.
     A negative FONT_ASCENT and a FONTBOUNDINGBOX of height 0 count as absent.
     This is the value `drawText` places glyphs by. *)
  val ascent : font -> int

  (* Pixels from the baseline to the bottom of a line: FONT_DESCENT when a
     non-negative FONT_ASCENT is given, else minus the FONTBOUNDINGBOX y
     offset when that box has a positive height, else 0.
     `ascent f + descent f = height f` holds in exactly those first two
     cases.  In the third (no usable FONT_ASCENT and no FONTBOUNDINGBOX of
     positive height) `height f` and `descent f` are 0 while `ascent f` is
     the top of the tallest glyph, so the sum is `height f` only when no
     glyph rises above the baseline. *)
  val descent : font -> int

  (* FONTBOUNDINGBOX as declared (a missing or unreadable x offset reads as 0).
     A font with no FONTBOUNDINGBOX reports the union of the boxes of the
     glyphs read, in the same convention: (xoff, yoff) is the lower-left corner
     relative to the pen on the baseline, x to the right and y up. *)
  val boundingBox : font -> { w : int, h : int, xoff : int, yoff : int }

  (* The declared DEFAULT_CHAR, if any and not negative.  The glyph actually
     used for missing characters is DEFAULT_CHAR when that glyph exists with
     an encoding in 0..255, else '?', else a blank bounding-box cell. *)
  val defaultChar : font -> int option

  (* Does the font define a glyph for this character itself (no fallback)? *)
  val hasGlyph : font -> char -> bool

  (* BBX size and offsets plus the advance of the glyph `drawText` would draw
     for this character (the default glyph when it has none). *)
  val glyphMetrics : font -> char -> metrics

  (* --- code points ---

     Every glyph with ENCODING >= 0 is reachable by its code, whatever its
     size; a `char` is the code `Char.ord` gives.  When an encoding is repeated
     the last record wins, as it does for `glyph`. *)

  (* The glyph defined for a code point, or NONE (no fallback).  `bits` is a
     fresh copy, as from `glyph`. *)
  val glyphAt : font -> int -> { w : int, h : int, bits : bool array } option
  val glyphMetricsAt : font -> int -> metrics option
  val hasGlyphAt : font -> int -> bool

  (* Advance of the glyph drawn for a code point (the default glyph's when the
     code point has none, as `advance` does). *)
  val advanceAt : font -> int -> int

  (* Every encoded code point, ascending, each once. *)
  val codePoints : font -> int list

  (* Number of glyph records with a negative ENCODING (or none at all).  They
     are counted by `numGlyphs` but cannot be looked up. *)
  val numUnencoded : font -> int

  (* `drawText` and `measure` over code points instead of bytes.  Code point
     10 starts a new line; any code point without a glyph (negative ones
     included) draws the default glyph. *)
  val drawCodePoints :
       Image.image
    -> { x : int, y : int, scale : int, color : Image.rgba8 }
    -> font
    -> int list
    -> Image.image
  val measureCodePoints : font -> int list -> int * int

  (* Decode UTF-8 to code points.  Total: each maximal ill-formed subsequence
     (Unicode Standard, section 3.9, table 3-7 and "U+FFFD substitution of
     maximal subparts") becomes one U+FFFD (65533), so overlong forms,
     surrogates, values above U+10FFFF, stray continuation bytes and truncated
     sequences never raise. *)
  val decodeUtf8 : string -> int list

  (* `drawCodePoints` / `measureCodePoints` of `decodeUtf8 text`.  An
     ill-formed sequence draws the glyph for U+FFFD, or the default glyph when
     the font has none. *)
  val drawUtf8 :
       Image.image
    -> { x : int, y : int, scale : int, color : Image.rgba8 }
    -> font
    -> string
    -> Image.image
  val measureUtf8 : font -> string -> int * int

  (* --- header and properties --- *)

  (* A value in the STARTPROPERTIES..ENDPROPERTIES block: a quoted string
     (a doubled quote inside it stands for one quote) or an integer.  A value
     that is neither (unquoted text, or an integer outside the 32-bit range)
     is kept as the `Str` of its text, and a quoted string with no closing
     quote runs to the end of its line. *)
  datatype prop = Str of string | Num of int

  (* The FONT line (the font's name, usually an XLFD), "" when absent. *)
  val name : font -> string

  (* The SIZE line: point size and x / y resolution in dots per inch.  NONE
     when absent or not three integers. *)
  val size : font -> { point : int, xres : int, yres : int } option

  (* The text of each COMMENT line, in file order. *)
  val comments : font -> string list

  (* Every property in the properties block, in file order. *)
  val properties : font -> (string * prop) list

  (* One property by name; the last one when a name is repeated. *)
  val property : font -> string -> prop option

  (* The STARTCHAR name of the glyph defined for a code point. *)
  val glyphName : font -> int -> string option

  (* The scalable width (SWIDTH x y, in 1/1000 of the point size) of the glyph
     defined for a code point: its own, else the font-level SWIDTH.  NONE when
     the code point has no glyph or no readable SWIDTH applies. *)
  val scalableWidthAt : font -> int -> (int * int) option

  (* --- batched, in-place and composited drawing --- *)

  (* Draw several strings into ONE copy of `img`, in list order.  The result
     equals folding `drawText` over the list, without copying the image once
     per string. *)
  val drawTexts :
       Image.image
    -> { x : int, y : int, scale : int, color : Image.rgba8, text : string } list
    -> font
    -> Image.image

  (* Draw straight into a caller-owned RGBA8 buffer (row-major, 4 bytes per
     pixel, as `Image.image`'s `data`).  Writes the same bytes `drawText`
     would.  Raises `Font` if `width` or `height` is negative or `data` is not
     exactly `4 * width * height` bytes long. *)
  val drawTextInto :
       { width : int, height : int, data : Word8Array.array }
    -> { x : int, y : int, scale : int, color : Image.rgba8 }
    -> font
    -> string
    -> unit

  (* `drawText` with two options.
     `blend = true` composites each pixel source-over (straight alpha) instead
     of overwriting it, with sml-raster's `blendPixel` rounding: for source
     alpha `a` and destination alpha `da`,
         ao    = a * 255 + da * (255 - a)
         color = (src * a * 255 + dst * da * (255 - a) + ao div 2) div ao
         alpha = (ao + 127) div 255
     and a source alpha of 0 leaves the pixel alone.
     `background = SOME c` first fills every glyph's cell (its advance wide,
     the font height tall, from the top of the line) with `c`, using the same
     overwrite-or-blend rule; all cells of the text are filled before any
     glyph is drawn, so a glyph overhanging its cell is not painted over.
     With `background = NONE` and `blend = false` this is `drawText`. *)
  val drawTextWith :
       Image.image
    -> { x : int, y : int, scale : int, color : Image.rgba8
       , background : Image.rgba8 option, blend : bool }
    -> font
    -> string
    -> Image.image
  val drawCodePointsWith :
       Image.image
    -> { x : int, y : int, scale : int, color : Image.rgba8
       , background : Image.rgba8 option, blend : bool }
    -> font
    -> int list
    -> Image.image
end
