(* demo.sml - build ONE scene of canvas2d commands and render it through BOTH
   backends: a raster PNG (assets/logo.png) and an SVG document
   (assets/logo.svg). Deterministic and byte-identical across compilers. *)

open Canvas2d

fun hex s = valOf (Color.fromHex s)

val bg    = hex "#0f172aff"
val blue  = hex "#3b82f6ff"
val green = hex "#22c55eff"
val amber = hex "#f59e0bff"
val white = hex "#f8fafcff"

val W = 240 and H = 160

val scene : scene =
  [ FillRect ({ x = 20.0, y = 24.0, w = 80.0, h = 52.0 }, blue)
  , Fill { path = [ MoveTo (128.0, 24.0), LineTo (212.0, 24.0)
                  , LineTo (170.0, 78.0), Close ], color = green }
  , Stroke { path = [ MoveTo (20.0, 132.0)
                    , QuadTo ((80.0, 96.0), (140.0, 132.0))
                    , CubicTo ((175.0, 152.0), (200.0, 100.0), (224.0, 130.0)) ]
           , color = amber, width = 3.0 }
  , Text { x = 26.0, y = 38.0, text = "CANVAS2D", color = white, scale = 3 } ]

(* raster backend -> PNG *)
val img = toImage { width = W, height = H, background = bg } scene
val () =
  let val os = BinIO.openOut "assets/logo.png"
  in BinIO.output (os, Image.encodePng img); BinIO.closeOut os end

(* svg backend -> SVG (same scene) *)
val svg = toSvg { width = W, height = H } scene
val () =
  let val os = TextIO.openOut "assets/logo.svg"
  in TextIO.output (os, svg ^ "\n"); TextIO.closeOut os end

val () = print ("sml-canvas2d demo: wrote assets/logo.png ("
                ^ Int.toString (Word8Vector.length (Image.encodePng img))
                ^ " bytes) and assets/logo.svg\n")
val () = print svg
val () = print "\n"
