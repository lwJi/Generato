(* ::Package:: *)

(* CarpetXGPU.wl, the backend table of CarpetXGPU code *)

(* (c) Liwei Ji, 01/2025 *)

(*
    The file is one DefineBackend call. Its formatters are bound by the With
    around the call, so the file assigns no symbol. A formatter takes one
    statement and returns its lines, and reads nothing else.

    A load brings one component into scope as a local of its bare name:

      gridLoad    a grid function is read from gf_<variable>, at the index the
                  layout rule gives
      tileLoad    a tile is read from tl_<variable>, at the same index
      derivLoad   a derivative that is not stored is computed from the
                  component it differentiates. The record of its variable
                  has the order, and the record of the component its
                  directions and the component it differentiates. It reads
                  the relation, so it is registered with Requires
      declare     a temporary is declared, to be assigned later. It gives
                  the temporary no value, so it is registered with Declares

    A component of a value storage is a local that holds its value at the
    point, so its pointer has a name of its own, p_<name>, and it has two
    loads: "Pointer", the copy of the pointer, which stands outside the
    loop, and "In", the read of the value through it:

      gridPointer   the pointer of a grid function, from gf_<variable>
      tilePointer   the pointer of a tile, from tl_<variable>
      valueLoad     the value, read through p_<name> at the point index:
                    p_ and the C text of the "Expr" of the component. It
                    brings the value into scope, so it is registered with
                    LoadsValue

    A store is rendered by the defaults in src/Backend.wl, except that a
    temporary is declared const, by the bare name of the component.
*)

With[
  {
    gridLoad =
      Function[statement,
        {
          "const auto " <> statement["Component", "Name"]
          <> " = gf_" <> statement["Variable", "Name"]
          <> IndexSuffix[statement["Variable"], statement["Component"]] <> ";"
        }
      ],
    tileLoad =
      Function[statement,
        {
          "const auto " <> statement["Component", "Name"]
          <> " = tl_" <> statement["Variable", "Name"]
          <> IndexSuffix[statement["Variable"], statement["Component"]] <> ".ptr;"
        }
      ],
    derivLoad =
      Function[statement,
        {
          "const auto " <> statement["Component", "Name"]
          <> " = calcderivs" <> ToString[statement["Variable", "Order"]] <> "_"
          <> StringJoin[ToString /@ statement["Component", "Directions"]]
          <> "(" <> BaseComponent[statement["Component"], statement["Base"]]["Name"] <> ", p.i, p.j, p.k);"
        }
      ],
    declare =
      Function[statement,
        {"auto " <> statement["Component", "Name"] <> ";"}
      ],
    gridPointer =
      Function[statement,
        {
          "const auto p_" <> statement["Component", "Name"]
          <> " = gf_" <> statement["Variable", "Name"]
          <> IndexSuffix[statement["Variable"], statement["Component"]] <> ";"
        }
      ],
    tilePointer =
      Function[statement,
        {
          "const auto p_" <> statement["Component", "Name"]
          <> " = tl_" <> statement["Variable", "Name"]
          <> IndexSuffix[statement["Variable"], statement["Component"]] <> ".ptr;"
        }
      ],
    valueLoad =
      Function[statement,
        {
          "const auto " <> statement["Component", "Name"]
          <> " = p_" <> CText[statement["Component", "Expr"]] <> ";"
        }
      ]
  },
  DefineBackend["CarpetXGPU", <|
    "Load" -> <|
      "In" -> <|"Grid" -> gridLoad, "Tile" -> tileLoad, "GridValue" -> LoadsValue[valueLoad], "TileValue" -> LoadsValue[valueLoad]|>,
      "Out" -> <|"Grid" -> gridLoad, "Tile" -> tileLoad|>,
      "Pointer" -> <|"GridValue" -> gridPointer, "TileValue" -> tilePointer|>,
      "Derivs" -> <|"Temp" -> Requires["DerivativeOf", derivLoad]|>,
      "Temp" -> <|"Temp" -> Declares[declare]|>
    |>,
    "Store" -> <|"Temp" -> <|All -> DeclareAssign|>|>
  |>]
];
