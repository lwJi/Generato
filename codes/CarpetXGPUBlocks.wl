(* ::Package:: *)

(* CarpetXGPUBlocks.wl, the backend table of the body of a CarpetX kernel that takes its derivatives in blocks *)

(* (c) Liwei Ji, 12/2026 *)

(*
    The file is one DefineBackend call. Its formatters are bound by the Withs
    around the call, so the file assigns no symbol. A formatter takes one
    statement and returns its lines, and reads nothing else.

    The backend is CarpetXGPU, and what the body of such a kernel has that no
    other has. The file it writes is the body of a loop over points, with no
    loop of its own. Its statements are the body of the lambda that a thorn
    hands to Blocks::loop, of the header finitediffx_blocks.hxx of the thorn
    FiniteDiffX, and the thorn includes the file there. The header has the
    loop and the stencils, which take the derivatives of a field and store
    them nowhere, and it says what stands behind each name. The names the
    statements read, of which the first four are the arguments of the
    lambda:

      ijk             the index of the point in a grid function
      p               the point, for its coordinates
      store           whether this thread stores what it computes
      stencils        the derivatives and the dissipation of one component
                      of a field at the point: stencils.first(pointer) has
                      the members d1, d2, d3 and diss, and
                      stencils.second(pointer) those and dd11, dd12, dd13,
                      dd22, dd23 and dd33
      p_<component>   the pointer of each component of a field, which the
                      stencils and the value loads read. A body that
                      starts with the "Pointer" load of CarpetXGPU declares
                      it itself, from gf_<variable>

    A field is bound as a value storage, and its derivatives and its
    dissipation as temporaries:

      stencilsFirst    the stencils of one component of a field at the point,
                       as the local st_<component>
      stencilsSecond   the same with the second derivatives too. On a device
                       it ends with a barrier, where the threads of a tile
                       wait for each other, so it is registered with Barrier
      fromStencils     a derivative, read from the stencils of the component
                       it differentiates. The record of its variable has the
                       order, and the record of the component its directions
                       and the component it differentiates. It reads the
                       relation, so it is registered with Requires
      dissipation      the dissipation of a field, read from the stencils of
                       the component it is the dissipation of, which the
                       record of the component has. It reads the relation
                       too
      valueLoadAgain   the value of a component at the point, into a local
                       that is not const: the load of a field whose value is
                       loaded again. A field that is loaded once is loaded
                       with "In", which CarpetXGPU has
      valueAgain       the value, loaded into that local again
      storeIf          a store to the grid is under `store`: on a device a
                       thread of a tile that reaches past the box computes a
                       point that another tile stores

    `if (store)` is the one branch the backend writes, and it guards a store
    and nothing else. That is the header's rule about barriers: on a device
    every thread of a block makes the same calls of stencils.second, so no
    branch stands around one. The header states the rule and nothing checks
    it, here or there.

    The two value loads bring the value into scope, so they are registered
    with LoadsValue. Their roles tell Generate which one must come first.
    Every other store is the one of CarpetXGPU or of the
    defaults in src/Backend.wl: "Begin" declares a sum with its first terms,
    which is a temporary, and "AddTo" adds to it.

    "Field" names the loads of a field by what each is for, which is how
    Generate knows the Load nodes a Field node of a script stands for: the
    stencils of a component with "First", or with "Second" where a second
    derivative of the field is bound, each of its derivatives with
    "Stencil", and its dissipation with "Dissipation".
*)

With[
  {
    stencils =
      Function[{kind, statement},
        {
          "const auto st_" <> statement["Component", "Name"]
          <> " = stencils." <> kind <> "(p_" <> statement["Component", "Name"] <> " + ijk);"
        }
      ]
  },
  With[
    {
      stencilsFirst =
        Function[statement, stencils["first", statement]],
      stencilsSecond =
        Function[statement, stencils["second", statement]],
      fromStencils =
        Function[statement,
          {
            "const auto " <> statement["Component", "Name"]
            <> " = st_" <> BaseComponent[statement["Component"], statement["Base"]]["Name"]
            <> "." <> StringRepeat["d", statement["Variable", "Order"]]
            <> StringJoin[ToString /@ statement["Component", "Directions"]] <> ";"
          }
        ],
      dissipation =
        Function[statement,
          {
            "const auto " <> statement["Component", "Name"]
            <> " = st_" <> BaseComponent[statement["Component"], statement["Base"]]["Name"] <> ".diss;"
          }
        ],
      valueLoadAgain =
        Function[statement,
          {
            "auto " <> statement["Component", "Name"]
            <> " = p_" <> CText[statement["Component", "Expr"]] <> ";"
          }
        ],
      valueAgain =
        Function[statement,
          {statement["Component", "Name"] <> " = p_" <> CText[statement["Component", "Expr"]] <> ";"}
        ],
      storeIf =
        Function[statement,
          {"if (store)", CText[statement["Component", "Expr"]], "=", RHSText[statement], ";", ""}
        ]
    },
    DefineBackend["CarpetXGPUBlocks", <|
      "Extends" -> "CarpetXGPU",
      "Load" -> <|
        "First" -> <|"GridValue" -> stencilsFirst|>,
        "Second" -> <|"GridValue" -> Barrier[stencilsSecond]|>,
        "Stencil" -> <|"Temp" -> Requires["DerivativeOf", fromStencils]|>,
        "Dissipation" -> <|"Temp" -> Requires["DissipationOf", dissipation]|>,
        "InAgain" -> <|"GridValue" -> LoadsValue[valueLoadAgain, "Mutable"]|>,
        "Again" -> <|"GridValue" -> LoadsValue[valueAgain, "Reload"]|>
      |>,
      "Store" -> <|"Out" -> <|"Grid" -> storeIf|>|>,
      "Field" -> <|"Stencils" -> {"First", "Second"}, "Derivative" -> "Stencil", "Dissipation" -> "Dissipation"|>
    |>]
  ]
];
