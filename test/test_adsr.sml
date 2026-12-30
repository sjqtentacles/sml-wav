(* test_adsr.sml -- ADSR envelope shape.

   Uses a clean 1 kHz rate with 100-sample (0.1 s) attack/decay/release and a
   0.5 level so every region boundary lands on an exact sample, then asserts
   the piecewise-linear gain at known indices and the global shape (starts at
   0, peaks at 1, ends near 0). *)

structure AdsrTests =
struct
  open Support
  structure H = Harness
  structure A = Wav.Adsr

  val env : A.t = { attack = 0.1, decay = 0.1, sustain = 0.5, release = 0.1 }

  fun at (a, i) = Array.sub (a, i)

  fun run () =
    let
      val () = H.section "envelope piecewise-linear shape"
      val e = A.envelope env { rate = 1000, dur = 0.5 }   (* 500 samples *)
      val () = H.checkInt "envelope length = 500" (500, Array.length e)
      (* attack 0 -> 1 over [0,100) *)
      val () = checkReal "attack start = 0"     (0.0,  at (e, 0))
      val () = checkReal "attack midpoint = .5" (0.5,  at (e, 50))
      val () = checkReal "attack/decay seam = 1"(1.0,  at (e, 100))
      (* decay 1 -> 0.5 over [100,200) *)
      val () = checkReal "decay midpoint = .75" (0.75, at (e, 150))
      (* sustain hold at 0.5 over [200,400) *)
      val () = checkReal "sustain at 250" (0.5, at (e, 250))
      val () = checkReal "sustain at 399" (0.5, at (e, 399))
      (* release 0.5 -> 0 over [400,500) *)
      val () = checkReal "release start = .5"   (0.5,  at (e, 400))
      val () = checkReal "release midpoint = .25"(0.25, at (e, 450))

      val () = H.section "global shape"
      val () = H.check "peak gain = 1.0" (approx (1.0, W.peak e))
      val () = H.check "attack is non-decreasing"
                 (let fun loop i = i >= 100 orelse
                        (at (e, i) <= at (e, i + 1) + eps andalso loop (i + 1))
                  in loop 0 end)
      val () = H.check "release tail is small" (at (e, 499) < 0.01)

      val () = H.section "apply multiplies signal by envelope"
      val sig0 = Array.tabulate (500, fn _ => 1.0)
      val applied = A.apply env 1000 sig0
      val () = H.checkInt "apply preserves length" (500, Array.length applied)
      val () = H.check "apply equals envelope on a DC signal"
                 (approxArr 1E~9 (e, applied))

      val () = H.section "notes shorter than attack + decay + release"
      (* no step is steeper than the attack or release ramp allows *)
      fun maxStep a =
        let fun loop (i, m) =
              if i >= Array.length a then m
              else loop (i + 1, Real.max (m, Real.abs (at (a, i) - at (a, i - 1))))
        in loop (1, 0.0) end
      fun last a = at (a, Array.length a - 1)
      (* release cuts the decay at 150 samples, where the gain is 0.75 *)
      val d = A.envelope env { rate = 1000, dur = 0.25 }
      val () = checkReal "decay runs until the release" (0.755, at (d, 149))
      val () = checkReal "release starts at the level reached" (0.75, at (d, 150))
      val () = checkReal "release midpoint" (0.375, at (d, 200))
      val () = H.check "no jump" (maxStep d < 0.0101)
      (* attack (100) and release (100) share 150 samples equally *)
      val s = A.envelope env { rate = 1000, dur = 0.15 }
      val () = checkReal "shortened attack peaks at 1" (1.0, at (s, 75))
      val () = checkReal "shortened release ends near 0" (1.0 / 75.0, last s)
      val () = H.check "no jump" (maxStep s < 0.0134)
      (* shorter than the release alone: still audible, still fades *)
      val t = A.envelope env { rate = 1000, dur = 0.08 }
      val () = checkReal "note shorter than its release still sounds" (1.0, W.peak t)
      val () = checkReal "and still fades out" (0.025, last t)
      (* no release asked for: the attack is just cut off *)
      val c = A.envelope { attack = 0.1, decay = 0.1, sustain = 0.5, release = 0.0 }
                { rate = 1000, dur = 0.05 }
      val () = checkReal "release = 0 leaves the attack slope alone" (0.49, last c)
      val () = H.checkInt "empty note" (0,
                 Array.length (A.envelope env { rate = 1000, dur = 0.0 }))

      (* 0.29 * 100.0 evaluates to just under 29 *)
      val () = H.section "segment lengths are not cut short by rounding"
      val () = H.checkInt "envelope 0.7 s at 44100" (30870,
                 Array.length (A.envelope env { rate = 44100, dur = 0.7 }))
      val a29 = A.envelope { attack = 0.29, decay = 0.29, sustain = 0.5, release = 0.29 }
                  { rate = 100, dur = 1.0 }
      val () = checkReal "attack takes 29 samples" (28.0 / 29.0, at (a29, 28))
      val () = checkReal "decay takes 29 samples" (1.0 - 0.5 * 28.0 / 29.0, at (a29, 57))
      val () = checkReal "release takes 29 samples" (0.5 / 29.0, at (a29, 99))
    in () end
end
