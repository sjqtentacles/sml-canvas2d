(* Tests for sml-canvas2d: the rasterizer is checked against the raw sml-raster
   primitives (byte-exact images), transforms via `apply`, and the SVG backend
   against a golden string whose coordinates are all fmtReal-formatted. *)

structure Tests =
struct
  open Harness
  open Canvas2d

  (* colors (real channels) and their expected packed rgba8 *)
  val white : color = { r = 1.0, g = 1.0, b = 1.0, a = 1.0 }
  val red   : color = { r = 1.0, g = 0.0, b = 0.0, a = 1.0 }
  val green : color = { r = 0.0, g = 1.0, b = 0.0, a = 1.0 }
  val blue  : color = { r = 0.0, g = 0.0, b = 1.0, a = 1.0 }

  fun rgba8 (r, g, b, a) : Image.rgba8 =
    { r = Word8.fromInt r, g = Word8.fromInt g, b = Word8.fromInt b, a = Word8.fromInt a }
  val white8 = rgba8 (255, 255, 255, 255)
  val red8   = rgba8 (255, 0, 0, 255)
  val green8 = rgba8 (0, 255, 0, 255)
  val blue8  = rgba8 (0, 0, 255, 255)

  val W = 20 and H = 20
  fun blank () = Raster.blank (W, H) white8
  fun img scene = toImage { width = W, height = H, background = white } scene

  fun pxEq (img, (x, y), c) = Image.getPixel img (x, y) = c

  fun runAll () =
    let
      (* ---- empty scene -> solid background ---- *)
      val () = section "background"
      val () = check "empty scene == raster blank" (img [] = blank ())

      (* ---- single FillRect == Raster.fillRect ---- *)
      val () = section "fillRect"
      val fr = img [ FillRect ({ x = 2.0, y = 3.0, w = 5.0, h = 4.0 }, red) ]
      val frExp = Raster.fillRect (blank ()) { x = 2, y = 3, w = 5, h = 4 } red8
      val () = check "FillRect matches raster fillRect" (fr = frExp)
      val () = check "FillRect pixel set"   (pxEq (fr, (2, 3), red8))
      val () = check "FillRect pixel clear" (pxEq (fr, (0, 0), white8))

      (* ---- Fill triangle == Raster.fillTriangle ---- *)
      val () = section "fill triangle"
      val tri = [ MoveTo (2.0, 2.0), LineTo (15.0, 3.0), LineTo (5.0, 16.0), Close ]
      val ti = img [ Fill { path = tri, color = green } ]
      val tiExp = Raster.fillTriangle (blank ()) ((2, 2), (15, 3), (5, 16)) green8
      val () = check "Fill triangle matches raster fillTriangle" (ti = tiExp)

      (* ---- bezier flattening is deterministic + fills ---- *)
      val () = section "bezier"
      val q = [ MoveTo (2.0, 2.0)
              , QuadTo ((18.0, 2.0), (18.0, 18.0))
              , LineTo (2.0, 18.0), Close ]
      val b1 = img [ Fill { path = q, color = blue } ]
      val b2 = img [ Fill { path = q, color = blue } ]
      val () = check "bezier fill deterministic" (b1 = b2)
      val () = check "bezier fills an interior pixel" (pxEq (b1, (4, 14), blue8))

      (* ---- affine transforms via apply ---- *)
      val () = section "transforms"
      val (ix, iy) = apply identity (3.0, 4.0)
      val () = check "identity apply" (Real.== (ix, 3.0) andalso Real.== (iy, 4.0))
      val (tx, ty) = apply (translate (10.0, 5.0)) (3.0, 4.0)
      val () = check "translate apply" (Real.== (tx, 13.0) andalso Real.== (ty, 9.0))
      val (sx, sy) = apply (scale (2.0, 3.0)) (4.0, 5.0)
      val () = check "scale apply" (Real.== (sx, 8.0) andalso Real.== (sy, 15.0))
      val (rx, ry) = apply (rotate (Math.pi / 2.0)) (1.0, 0.0)
      val () = check "rotate pi/2 maps (1,0)->(0,1)"
                 (Real.round rx = 0 andalso Real.round ry = 1)
      (* compose: translate after scale *)
      val m = compose (translate (1.0, 1.0), scale (2.0, 2.0))
      val (cx, cy) = apply m (3.0, 4.0)
      val () = check "compose apply" (Real.== (cx, 7.0) andalso Real.== (cy, 9.0))

      (* ---- Transform command moves a rect ---- *)
      val () = section "transform cmd"
      val mv = img [ Transform (translate (3.0, 0.0))
                   , FillRect ({ x = 0.0, y = 0.0, w = 2.0, h = 2.0 }, red) ]
      val () = check "translated rect at x=3" (pxEq (mv, (3, 0), red8))
      val () = check "origin untouched"        (pxEq (mv, (0, 0), white8))

      (* ---- Save / Restore restores the transform ---- *)
      val () = section "save/restore"
      val sr = img [ Save, Transform (translate (10.0, 0.0)), Restore
                   , FillRect ({ x = 0.0, y = 0.0, w = 2.0, h = 2.0 }, red) ]
      val () = check "Restore undoes the transform" (pxEq (sr, (0, 0), red8))

      (* ---- Clip restricts FillRect ---- *)
      val () = section "clip"
      val cl = img [ Clip { x = 0.0, y = 0.0, w = 4.0, h = 4.0 }
                   , FillRect ({ x = 0.0, y = 0.0, w = 20.0, h = 20.0 }, red) ]
      val () = check "inside clip filled"   (pxEq (cl, (3, 3), red8))
      val () = check "outside clip skipped" (pxEq (cl, (10, 10), white8))

      (* ---- SVG backend golden ---- *)
      val () = section "toSvg"
      val scene =
        [ FillRect ({ x = 0.0, y = 0.0, w = 4.0, h = 4.0 }, red)
        , Fill { path = [ MoveTo (0.0, 0.0), LineTo (4.0, 0.0)
                        , LineTo (0.0, 4.0), Close ], color = green } ]
      val golden =
        "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"4\" height=\"4\" viewBox=\"0 0 4 4\">\n"
        ^ "  <rect x=\"0.0\" y=\"0.0\" width=\"4.0\" height=\"4.0\" fill=\"#ff0000ff\"/>\n"
        ^ "  <path d=\"M 0.0 0.0 L 4.0 0.0 L 0.0 4.0 Z\" fill=\"#00ff00ff\"/>\n"
        ^ "</svg>"
      val () = checkString "svg golden" (golden, toSvg { width = 4, height = 4 } scene)

      (* ---- pixel-determinism golden checksums ----
         A rolling checksum of the raw RGBA bytes of a rendered scene. These
         goldens are byte-identical across MLton and Poly/ML; the bezier-stroke
         case in particular guards against compiler-dependent coordinate
         rounding (the reason canvas2d rounds via floor(x+0.5), not Real.round). *)
      val () = section "pixel determinism"
      val darkbg : color = { r = 0.05, g = 0.10, b = 0.20, a = 1.0 }
      val amber : color = { r = 0.95, g = 0.60, b = 0.05, a = 1.0 }
      fun csum scene =
        let
          val { data, ... } = toImage { width = 240, height = 160, background = darkbg } scene
          val n = Word8Vector.length data
          fun loop (i, acc) =
            if i >= n then acc
            else loop (i + 1, (acc * 131 + Word8.toInt (Word8Vector.sub (data, i))) mod 1000000)
        in loop (0, 0) end
      val triScene = [ Fill { path = [ MoveTo (128.0, 24.0), LineTo (212.0, 24.0)
                                     , LineTo (170.0, 78.0), Close ], color = green } ]
      val strkScene = [ Stroke { path = [ MoveTo (20.0, 132.0)
                                        , QuadTo ((80.0, 96.0), (140.0, 132.0))
                                        , CubicTo ((175.0, 152.0), (200.0, 100.0), (224.0, 130.0)) ]
                                , color = amber, width = 3.0 } ]
      val txtScene = [ Text { x = 26.0, y = 38.0, text = "CANVAS2D", color = white, scale = 3 } ]
      val () = checkInt "triangle fill checksum" (24620,  csum triScene)
      val () = checkInt "bezier stroke checksum" (898076, csum strkScene)
      val () = checkInt "text checksum"          (319940, csum txtScene)

      (* ---- fmtReal spot checks ---- *)
      val () = section "fmtReal"
      val () = checkString "fmtReal 10.0" ("10.0", fmtReal 10.0)
      val () = checkString "fmtReal neg"  ("-2.5", fmtReal (~2.5))
      val () = checkString "fmtReal zero" ("0.0",  fmtReal 0.0)
    in
      ()
    end

  fun run () = (reset (); runAll (); Harness.run ())
end
