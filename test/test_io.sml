(* test_io.sml -- WAV container I/O.

   Asserts the exact RIFF/fmt /data byte layout of an encoded blob, then checks
   that decode is a left inverse of encode on PCM whose samples sit exactly on
   the fixed-point grid (k/32767 for 16-bit, k/8388607 for 24-bit), so the
   round-trip is exact rather than merely close. *)

structure IoTests =
struct
  open Support
  structure H = Harness

  (* A PCM whose samples are exact 16-bit codes / 32767, so encode->decode is
     lossless.  Two channels, 4 frames. *)
  fun gridPcm () =
    let
      val codes = Array.fromList [0, 32767, ~32767, 16384, ~8192, 12345, ~30000, 1]
      val samples = Array.tabulate (8, fn i => real (Array.sub (codes, i)) / 32767.0)
    in { rate = 44100, channels = 2, samples = samples } : W.pcm end

  (* --- hand-built WAVE files, for input `encode` never produces --- *)
  fun ascii s = List.map Char.ord (String.explode s)
  fun le16 n = [n mod 256, n div 256]
  fun le32 n = le16 (n mod 65536) @ le16 (n div 65536)
  fun fmtBody (tag, channels, rate, bits) =
    le16 tag @ le16 channels @ rate @ le32 0 @ le16 0 @ le16 bits
  fun wave (fmt, dataSize, data) =
    Word8Vector.fromList (List.map Word8.fromInt
      (ascii "RIFF" @ le32 0 @ ascii "WAVE"
       @ ascii "fmt " @ le32 (List.length fmt) @ fmt
       @ ascii "data" @ dataSize @ data))
  val pcmGuid = [1, 0, 0, 0, 0, 0, 16, 0, 128, 0, 0, 170, 0, 56, 155, 113]
  fun extensible guid = fmtBody (65534, 1, le32 8000, 16) @ le16 22 @ le16 16 @ le32 4 @ guid

  (* `f` raises Wav, not Subscript, Overflow, Domain, ... *)
  fun checkWav name f =
    H.check name ((ignore (f ()); false) handle W.Wav _ => true | _ => false)

  fun decodesTo name (expected, bytes) =
    H.check name
      (approxArr 1E~12 (Array.fromList expected, #samples (W.decode (bytes ())))
       handle _ => false)

  fun run () =
    let
      val pcm = gridPcm ()
      val bytes = W.encode pcm                 (* 16-bit *)
      val nData = 8 * 2                         (* 8 samples * 2 bytes *)

      (* ---- header byte assertions ---- *)
      val () = H.section "RIFF/WAVE/fmt /data byte layout"
      val () = H.checkString "RIFF tag" ("RIFF", tag (bytes, 0))
      val () = H.checkInt "RIFF chunk size = 36 + dataSize"
                 (36 + nData, u32 (bytes, 4))
      val () = H.checkString "WAVE tag" ("WAVE", tag (bytes, 8))
      val () = H.checkString "fmt  tag" ("fmt ", tag (bytes, 12))
      val () = H.checkInt "fmt chunk size = 16" (16, u32 (bytes, 16))
      val () = H.checkInt "audioFormat = 1 (PCM)" (1, u16 (bytes, 20))
      val () = H.checkInt "numChannels = 2" (2, u16 (bytes, 22))
      val () = H.checkInt "sampleRate = 44100" (44100, u32 (bytes, 24))
      val () = H.checkInt "byteRate = rate*ch*bytes" (44100 * 2 * 2, u32 (bytes, 28))
      val () = H.checkInt "blockAlign = ch*bytes" (2 * 2, u16 (bytes, 32))
      val () = H.checkInt "bitsPerSample = 16" (16, u16 (bytes, 34))
      val () = H.checkString "data tag" ("data", tag (bytes, 36))
      val () = H.checkInt "data chunk size" (nData, u32 (bytes, 40))
      val () = H.checkInt "total blob length = 44 + dataSize"
                 (44 + nData, Word8Vector.length bytes)

      (* ---- exact round-trip: decode o encode = id on grid PCM ---- *)
      val () = H.section "16-bit round-trip (decode o encode = id)"
      val dec = W.decode bytes
      val () = H.checkInt "rate preserved" (44100, #rate dec)
      val () = H.checkInt "channels preserved" (2, #channels dec)
      val () = H.checkInt "sample count preserved"
                 (8, Array.length (#samples dec))
      val () = H.check "samples bit-exact through 16-bit grid"
                 (approxArr 1E~12 (#samples pcm, #samples dec))

      (* ---- 24-bit round-trip ---- *)
      val () = H.section "24-bit round-trip"
      val codes24 = Array.fromList [0, 8388607, ~8388607, 4194304, ~1000000]
      val s24 = Array.tabulate (5, fn i => real (Array.sub (codes24, i)) / 8388607.0)
      val pcm24 = { rate = 22050, channels = 1, samples = s24 } : W.pcm
      val b24 = W.encodeBits 24 pcm24
      val () = H.checkInt "24-bit bitsPerSample" (24, u16 (b24, 34))
      val () = H.checkInt "24-bit blockAlign = 3" (3, u16 (b24, 32))
      val () = H.checkInt "24-bit data size = 5*3" (5 * 3, u32 (b24, 40))
      val dec24 = W.decode b24
      val () = H.checkInt "24-bit channels" (1, #channels dec24)
      val () = H.check "24-bit samples bit-exact"
                 (approxArr 1E~12 (s24, #samples dec24))

      (* ---- mono round-trip + clamping ---- *)
      val () = H.section "mono + clamping"
      val mono = { rate = 8000, channels = 1
                 , samples = Array.fromList [0.0, 0.5, ~0.5, 0.25] } : W.pcm
      val decM = W.decode (W.encode mono)
      val () = H.checkInt "mono channels" (1, #channels decM)
      val () = H.checkInt "mono sample count" (4, Array.length (#samples decM))
      (* an out-of-range sample clamps to full scale, then decodes to ~1.0 *)
      val hot = { rate = 8000, channels = 1, samples = Array.fromList [2.0, ~2.0] } : W.pcm
      val decH = W.decode (W.encode hot)
      val () = checkRealTol 1E~3 "over-range clamps to +1"
                 (1.0, Array.sub (#samples decH, 0))
      val () = checkRealTol 1E~3 "under-range clamps to -1"
                 (~1.0, Array.sub (#samples decH, 1))

      (* ---- error handling ---- *)
      val () = H.section "malformed input / bad depth"
      val () = H.checkRaises "decode of junk raises Wav"
                 (fn () => W.decode (Word8Vector.tabulate (10, fn _ => 0w0)))
      val () = H.checkRaises "encodeBits 8 raises Wav"
                 (fn () => W.encodeBits 8 mono)

      val half = [0, 64] and minusHalf = [0, 192]        (* +/- 16384 *)
      val h = 16384.0 / 32767.0
      val mono16 = fmtBody (1, 1, le32 8000, 16)

      val () = H.section "format tag"
      val () = checkWav "IEEE float raises Wav"
                 (fn () => W.decode (wave (fmtBody (3, 1, le32 8000, 32), le32 4, [0, 0, 128, 63])))
      val () = checkWav "mu-law raises Wav"
                 (fn () => W.decode (wave (fmtBody (7, 1, le32 8000, 8), le32 1, [255])))
      val () = decodesTo "extensible with the PCM sub-format decodes"
                 ([h], fn () => wave (extensible pcmGuid, le32 2, half))
      val () = checkWav "extensible with the float sub-format raises Wav"
                 (fn () => W.decode (wave (extensible (3 :: List.tl pcmGuid), le32 2, half)))
      val () = checkWav "extensible without a sub-format raises Wav"
                 (fn () => W.decode (wave (fmtBody (65534, 1, le32 8000, 16), le32 2, half)))

      val () = H.section "chunk sizes and fmt fields"
      val () = decodesTo "data size 0xFFFFFFFF reads to the end"
                 ([h, ~h], fn () => wave (mono16, [255, 255, 255, 255], half @ minusHalf))
      val () = decodesTo "data size 0x7FFFFFFF reads to the end"
                 ([h, ~h], fn () => wave (mono16, [255, 255, 255, 127], half @ minusHalf))
      val () = checkWav "empty fmt chunk raises Wav"
                 (fn () => W.decode (wave ([], le32 0, [])))
      val () = checkWav "15-byte fmt chunk raises Wav"
                 (fn () => W.decode (wave (List.take (mono16, 15), le32 2, half)))
      val () = checkWav "fmt chunk cut off by the end of input raises Wav"
                 (fn () => W.decode (Word8Vector.fromList (List.map Word8.fromInt
                    (ascii "RIFF" @ le32 0 @ ascii "WAVE" @ ascii "data" @ le32 0
                     @ ascii "fmt " @ le32 16 @ [1, 0]))))
      val () = checkWav "0 channels raises Wav"
                 (fn () => W.decode (wave (fmtBody (1, 0, le32 8000, 16), le32 2, half)))
      val () = checkWav "rate 0 raises Wav"
                 (fn () => W.decode (wave (fmtBody (1, 1, le32 0, 16), le32 2, half)))
      val () = checkWav "rate 2^31 raises Wav"
                 (fn () => W.decode (wave (fmtBody (1, 1, [0, 0, 0, 128], 16), le32 2, half)))
      val () = decodesTo "incomplete final frame is dropped"
                 ([h, ~h], fn () => wave (fmtBody (1, 2, le32 8000, 16), le32 6,
                                          half @ minusHalf @ half))

      val () = H.section "odd-sized data is padded"
      val () = H.checkInt "24-bit, 5 samples: blob length" (60, Word8Vector.length b24)
      val () = H.checkInt "RIFF size counts the pad byte" (52, u32 (b24, 4))
      val () = H.checkInt "24-bit, 4 samples: no pad" (56,
                 Word8Vector.length (W.encodeBits 24 mono))

      val () = H.section "NaN samples"
      val () = checkWav "encode of a NaN sample raises Wav"
                 (fn () => W.encode { rate = 8000, channels = 1
                                    , samples = Array.fromList [0.0, 0.0 / 0.0] })
      val () = H.check "infinite samples still clamp"
                 (approxArr 1E~12 (Array.fromList [1.0, ~1.0],
                    #samples (W.decode (W.encode
                      { rate = 8000, channels = 1
                      , samples = Array.fromList [Real.posInf, Real.negInf] }))))
    in () end
end
