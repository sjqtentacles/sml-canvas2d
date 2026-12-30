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

      (* ---- Fill paints the pixels whose centre is inside, even-odd ----
         `inside` is an independent test: it counts the edges crossed by a
         vertical ray, where the renderer works along rows. The shapes have no
         edge through a pixel centre, where the two may differ. *)
      val () = section "fill coverage"
      fun inside polys (px, py) =
        let
          fun crosses ((x0, y0), (x1, y1)) =
            (x0 < px) <> (x1 < px)
            andalso y0 + (px - x0) * (y1 - y0) / (x1 - x0) < py
          fun count (first :: rest) =
                let fun go (p, []) = if crosses (p, first) then 1 else 0
                      | go (p, q :: qs) = (if crosses (p, q) then 1 else 0) + go (q, qs)
                in go (first, rest) end
            | count [] = 0
        in List.foldl (fn (p, n) => count p + n) 0 polys mod 2 = 1 end
      fun covers (image, polys, c) =
        List.all (fn i =>
            let val x = i mod W and y = i div W
            in pxEq (image, (x, y), if inside polys (real x + 0.5, real y + 0.5) then c else white8) end)
          (List.tabulate (W * H, fn i => i))
      fun poly (p :: ps) = MoveTo p :: List.map LineTo ps @ [Close]
        | poly [] = []
      fun fillOf polys = img [ Fill { path = List.concat (List.map poly polys), color = green } ]
      fun square (x, y, s) = [(x, y), (x + s, y), (x + s, y + s), (x, y + s)]
      val tri = [ MoveTo (2.0, 2.0), LineTo (15.0, 3.1), LineTo (5.0, 16.0), Close ]
      val ti = img [ Fill { path = tri, color = green } ]
      val () = check "Fill triangle covers the pixel centres inside it"
                 (covers (ti, [[(2.0, 2.0), (15.0, 3.1), (5.0, 16.0)]], green8))
      val () = check "Fill of a square == FillRect"
                 (fillOf [square (0.0, 0.0, 4.0)]
                  = img [ FillRect ({ x = 0.0, y = 0.0, w = 4.0, h = 4.0 }, green) ])
      val () = check "Fill of a half-pixel square == FillRect"
                 (fillOf [square (2.5, 3.5, 6.25)]
                  = img [ FillRect ({ x = 2.5, y = 3.5, w = 6.25, h = 6.25 }, green) ])
      val shapes =
        [ ("two disjoint squares", [square (0.0, 0.0, 4.0), square (10.0, 0.0, 4.0)])
        , ("square with a hole", [square (1.0, 1.0, 12.0), square (4.0, 5.0, 4.0)])
        , ("pentagram", [[(10.1, 1.0), (15.2, 18.0), (1.3, 7.0), (19.1, 7.1), (5.2, 18.0)]])
        , ("partly off the image", [[(~9.3, 4.1), (31.7, ~6.2), (12.4, 40.3)]]) ]
      val () = List.app (fn (name, polys) =>
                 check ("Fill coverage: " ^ name) (covers (fillOf polys, polys, green8))) shapes
      (* after Close, drawing goes on from the start of the closed sub-path *)
      val () = check "LineTo after Close starts at the closed sub-path's start"
                 (img [ Fill { path = [ MoveTo (2.0, 2.0), LineTo (8.0, 2.0), LineTo (2.0, 8.0), Close
                                      , LineTo (12.0, 18.0), LineTo (4.0, 18.0) ], color = green } ]
                  = fillOf [ [(2.0, 2.0), (8.0, 2.0), (2.0, 8.0)]
                           , [(2.0, 2.0), (12.0, 18.0), (4.0, 18.0)] ])
      val () = check "Fill of fewer than 3 points paints nothing"
                 (img [ Fill { path = [MoveTo (3.0, 3.0)], color = green }
                      , Fill { path = [MoveTo (3.0, 3.0), LineTo (9.0, 9.0), Close], color = green }
                      , Fill { path = [], color = green } ] = blank ())

      (* ---- strokes ---- *)
      val () = section "stroke"
      fun stroke (width, path) = Stroke { path = path, color = red, width = width }
      val open3 = [ MoveTo (2.0, 2.0), LineTo (10.0, 2.0), LineTo (10.0, 10.0) ]
      val () = check "open path has no closing segment"
                 (pxEq (img [stroke (1.0, open3)], (6, 6), white8))
      val () = check "Close strokes the closing segment"
                 (img [stroke (1.0, open3 @ [Close])]
                  = img [stroke (1.0, open3 @ [LineTo (2.0, 2.0)])])
      val () = check "MoveTo is not joined to the previous sub-path"
                 (img [stroke (1.0, [ MoveTo (2.0, 2.0), LineTo (8.0, 2.0)
                                    , MoveTo (2.0, 9.0), LineTo (8.0, 9.0) ])]
                  = img [ stroke (1.0, [MoveTo (2.0, 2.0), LineTo (8.0, 2.0)])
                        , stroke (1.0, [MoveTo (2.0, 9.0), LineTo (8.0, 9.0)]) ])
      (* rows painted in column 7 by a horizontal line at y = 8 *)
      fun rowsAt8 cmds =
        let val i = img cmds
        in List.filter (fn y => pxEq (i, (7, y), red8)) (List.tabulate (H, fn y => y)) end
      val across = [MoveTo (2.0, 8.0), LineTo (14.0, 8.0)]
      val () = List.app (fn (w, rows) =>
                 checkIntList ("width " ^ fmtReal w) (rows, rowsAt8 [stroke (w, across)]))
                 [ (0.0, [8]), (1.0, [8]), (2.0, [7, 8]), (3.0, [7, 8, 9])
                 , (4.0, [6, 7, 8, 9]), (5.0, [6, 7, 8, 9, 10]) ]
      val () = checkIntList "width 2.5 under a rotation and its inverse"
                 ([7, 8, 9],
                  rowsAt8 [ Transform (rotate 1.85), Transform (rotate ~1.85)
                          , stroke (2.5, [MoveTo (2.0, 8.1), LineTo (14.0, 8.1)]) ])
      val () = check "a lone point strokes nothing, closed or not"
                 (img [ stroke (5.0, [MoveTo (5.0, 5.0)])
                      , stroke (5.0, [MoveTo (5.0, 5.0), Close]) ] = blank ())
      val () = checkIntList "width follows the transform"
                 ([6, 7, 8, 9],
                  rowsAt8 [ Transform (scale (4.0, 4.0))
                          , stroke (1.0, [MoveTo (0.5, 2.0), LineTo (3.5, 2.0)]) ])

      (* ---- coordinates far off the image ---- *)
      val () = section "far coordinates"
      fun try scene = SOME (img scene) handle _ => NONE
      val half = [(0.0, 0.0), (60000.0, 0.0), (0.0, 60000.0)]
      val () = check "Fill reaching 60000 px"
                 (try [ Fill { path = poly half, color = red } ]
                  = SOME (img [ FillRect ({ x = 0.0, y = 0.0, w = 20.0, h = 20.0 }, red) ]))
      val () = check "Fill past 2^31"
                 (try [ Fill { path = poly (square (~1E12, ~1E12 + 5.0, 1E12)), color = red }
                      , Fill { path = poly [(~1E12, 5.0), (1E12, 5.0), (1E12, 9.0), (~1E12, 9.0)]
                             , color = red } ]
                  = SOME (img [ FillRect ({ x = 0.0, y = 5.0, w = 20.0, h = 4.0 }, red) ]))
      val () = check "Stroke past 2^31"
                 (try [ stroke (2.0, [MoveTo (~1E12, 8.0), LineTo (1E12, 8.0)])
                      , stroke (1.0, [MoveTo (1E10, 3.0), LineTo (1E12, 3.0)]) ]
                  = SOME (img [ FillRect ({ x = 0.0, y = 7.0, w = 20.0, h = 2.0 }, red) ]))
      val () = List.app (fn m =>
                 check ("Strokes from -1E" ^ Int.toString m ^ " to 1E" ^ Int.toString m)
                   (let val far = Math.pow (10.0, real m)
                    in try [ stroke (1.0, [MoveTo (~far, 8.0), LineTo (far, 8.0)])
                           , stroke (1.0, [MoveTo (3.0, far / 3.0), LineTo (3.0, ~far)]) ]
                    end
                    = SOME (img [ FillRect ({ x = 0.0, y = 8.0, w = 20.0, h = 1.0 }, red)
                                , FillRect ({ x = 3.0, y = 0.0, w = 1.0, h = 20.0 }, red) ])))
                 [6, 15, 20, 200]
      val () = check "FillRect past 2^31"
                 (try [ FillRect ({ x = ~1E12, y = 5.0, w = 2E12, h = 4.0 }, red) ]
                  = SOME (img [ FillRect ({ x = 0.0, y = 5.0, w = 20.0, h = 4.0 }, red) ]))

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
      val cr = img [ Clip { x = 0.0, y = 0.0, w = 4.0, h = 4.0 }
                   , Transform (rotate 0.1)
                   , FillRect ({ x = 0.0, y = 0.0, w = 20.0, h = 20.0 }, red) ]
      val () = check "rotated FillRect: inside clip filled"   (pxEq (cr, (1, 3), red8))
      val () = check "rotated FillRect: outside clip skipped"
                 (pxEq (cr, (10, 10), white8) andalso pxEq (cr, (4, 3), white8)
                  andalso pxEq (cr, (1, 4), white8))

      (* ---- SVG backend golden ---- *)
      val () = section "toSvg"
      val scene =
        [ FillRect ({ x = 0.0, y = 0.0, w = 4.0, h = 4.0 }, red)
        , Fill { path = [ MoveTo (0.0, 0.0), LineTo (4.0, 0.0)
                        , LineTo (0.0, 4.0), Close ], color = green } ]
      val golden =
        "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"4\" height=\"4\" viewBox=\"0 0 4 4\">\n"
        ^ "  <rect x=\"0.0\" y=\"0.0\" width=\"4.0\" height=\"4.0\" fill=\"#ff0000ff\"/>\n"
        ^ "  <path d=\"M 0.0 0.0 L 4.0 0.0 L 0.0 4.0 Z\" fill=\"#00ff00ff\" fill-rule=\"evenodd\"/>\n"
        ^ "</svg>"
      val () = checkString "svg golden" (golden, toSvg { width = 4, height = 4 } scene)

      fun svgHas name (scene, part) =
        check name (String.isSubstring part (toSvg { width = 20, height = 20 } scene))
      val () = svgHas "svg fill: one M ... Z per sub-path"
                 ([ Fill { path = poly [(0.0, 0.0), (4.0, 0.0), (4.0, 4.0)]
                                  @ poly [(9.0, 0.0), (12.0, 0.0), (12.0, 4.0)], color = red } ],
                  "d=\"M 0.0 0.0 L 4.0 0.0 L 4.0 4.0 Z M 9.0 0.0 L 12.0 0.0 L 12.0 4.0 Z\"")
      val () = svgHas "svg stroke: Z only for a closed sub-path"
                 ([ stroke (1.0, open3 @ [Close, MoveTo (1.0, 1.0), LineTo (2.0, 1.0)]) ],
                  "d=\"M 2.0 2.0 L 10.0 2.0 L 10.0 10.0 Z M 1.0 1.0 L 2.0 1.0\"")
      val () = svgHas "svg stroke width follows the transform"
                 ([ Transform (scale (4.0, 4.0)), stroke (1.0, across) ], "stroke-width=\"4.0\"")
      fun text k = [ Text { x = 0.0, y = 0.0, text = "A", color = red, scale = k } ]
      val () = svgHas "svg text scale 2"  (text 2,  "font-size=\"14\"")
      val () = svgHas "svg text scale 0 is drawn at 1, as in toImage"  (text 0,  "font-size=\"7\"")
      val () = svgHas "svg text scale -1 is drawn at 1, as in toImage" (text ~1, "font-size=\"7\"")
      fun rejects f = (ignore (f ()); false) handle Image.Image _ => true
      val () = check "toSvg rejects a negative size, as toImage does"
                 (rejects (fn () => toSvg { width = ~5, height = 5 } [])
                  andalso rejects (fn () => toSvg { width = 5, height = ~5 } [])
                  andalso rejects (fn () => toImage { width = ~5, height = 5, background = white } []))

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
      val () = checkInt "triangle fill checksum" (611340, csum triScene)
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
