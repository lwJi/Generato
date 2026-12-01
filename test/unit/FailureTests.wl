(* ::Package:: *)

(* FailureTests.wl *)
(* Unit tests for Generato`Failure`, and for the error sites that used to return a value or abort *)

If[Environment["QUIET"] =!= "1", Print["Loading FailureTests.wl..."]];

(* Load Generato which includes Failure *)
If[!MemberQ[$Packages, "Generato`Failure`"],
  Needs["xAct`xCoba`", FileNameJoin[{Environment["GENERATO"], "src/Generato.wl"}]]
];

SetVerbose[False];
SetPrintDate[False];

failureTest::EWithText = "Stopped with `1` and `2`.";

(* ========================================= *)
(* Test: Stop *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* Stop issues the message and throws $Failed to the tag; what follows does not run *)
    failureReached = False;
    {
      Catch[
        Stop[failureTest::EWithText, 1, "two"];
        failureReached = True;
        "NoThrow",
        GeneratoFailure
      ],
      failureReached
    },
    {$Failed, False},
    {failureTest::EWithText},
    TestID -> "Stop-MessageThenTaggedThrow"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a message name that has text evaluates to it, so a name left unevaluated here has none *)
    Select[
      Hold[
        SetVerbose::EInvalidValue,
        GetDefaultManifold::NoManifolds,
        IsDefined::ETerm,
        RHSOf::Eargs,
        Generato`Equation`Private`SetEQNDetail::Evar,
        Generato`Equation`Private`SetEQNDetail::Evarrhs,
        Generato`Equation`Private`SetEQNDelayedDetail::Evar,
        ParseVar::EVar,
        ParseVar::EKey,
        ParseVar::EShape,
        ParseVar::ERank,
        ParseVar::ESymmetryType,
        ParseVar::EBase,
        ParseVar::EDerivativeOf,
        ParseVar::ETimeDerivativeOf,
        ParseVar::ESlots,
        ParseVar::ESymmetry,
        DeclareVar::EExists,
        DeclareVar::EDeclared,
        RecordBinding::EState,
        GridTensors::EBound,
        TileTensors::EBound,
        TempTensors::EBound,
        VariableRecord::EUnbound,
        ComponentRecord::EComponent,
        RequireChart::EChart,
        DefineBackend::EImport,
        ResolveBackend::EUnknown,
        ResolveBackend::EFile,
        ResolveBackend::ECycle,
        Render::EStorage,
        Render::ERelation,
        Render::EBase,
        Render::ELines,
        Render::EStatement,
        Generate::ENoValue,
        SetMainPrint::ERemoved,
        SetOutputFile::ERemoved,
        PrintInitializations::ERemoved,
        PrintEquations::ERemoved,
        pr::ERemoved,
        SetPVerbose::ERemoved,
        SetPrintHeaderMacro::ERemoved,
        SetSuffixUnprotected::ERemoved,
        SetCheckInputEquations::ERemoved,
        SetUseLetterForTensorComponent::ERemoved,
        SetUseLetterForTensorComponet::ERemoved,
        SetInterfaceWithNonCoordBasis::ERemoved,
        TestEQN::EFailed
      ],
      Function[name, !StringQ[name], HoldFirst]
    ],
    Hold[],
    TestID -> "Stop-EveryMessageRaisedInSrcHasText"
  ]
];

AppendTo[$AllTests,
  VerificationTest[
    (* a Catch without the tag does not catch it, so a script's own Catch cannot hide a failure *)
    Catch[
      Catch[Stop[failureTest::EWithText, 1, 2]; "NoThrow"];
      "InnerCatchReturned",
      GeneratoFailure
    ],
    $Failed,
    {failureTest::EWithText},
    TestID -> "Stop-PassesAnUntaggedCatch"
  ]
];

(* ========================================= *)
(* Test: sites that used to return a value or abort *)
(* ========================================= *)

AppendTo[$AllTests,
  VerificationTest[
    (* a failed check used to print and abort *)
    Catch[
      TestEQN[False, "the identity"];
      "NoThrow",
      GeneratoFailure
    ],
    $Failed,
    {TestEQN::EFailed},
    TestID -> "TestEQN-False-Stops"
  ]
];

(* ========================================= *)
(* Cleanup *)
(* ========================================= *)

ResetContext[];

If[Environment["QUIET"] =!= "1", Print["FailureTests.wl completed."]];
