module [Point, Points, CoordMap, Boundary, Interior, PairwiseAreaEntry, PairwiseAreas, Grid, RectangleCorners, Rectangle]

Point : { x : I64, y : I64 }
Points : List Point
CoordMap : Dict I64 I64
Boundary : Set Point
Interior : Set Point
PairwiseAreaEntry : { id1 : U64, id2 : U64, area : U64 }
PairwiseAreas : List PairwiseAreaEntry
Grid : { width : U64, height : U64, grid : List (List I64) }
RectangleCorners : (Point, Point)
Rectangle : { upper_left : Point, lower_right : Point }
