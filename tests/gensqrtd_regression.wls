(* Run from any directory: wolframscript -file tests/gensqrtd_regression.wls
   Requires the normal SparseRREF package installation beside SymbolBootstrap.wl. *)

repoRoot = DirectoryName[DirectoryName[ExpandFileName[$InputFileName]]];
If[Check[Get[FileNameJoin[{repoRoot, "SymbolBootstrap.wl"}]]; True, False] =!= True,
  Print["FAIL: unable to load SymbolBootstrap.wl and its dependencies"];
  Quit[1]
];

cases = {
  {"rational_alphabet", {x, y, x+y}, 0},
  {"single_root", {1+Sqrt[x+y]}, 1},
  {"overlapping_roots", {1+Sqrt[x+y], 1+Sqrt[x+y+z]}, 2},
  {"reversed_overlapping_roots", {1+Sqrt[x+y+z], 1+Sqrt[x+y]}, 2},
  {"different_constant", {1+Sqrt[x+y], 1+Sqrt[1+x+y]}, 2},
  {"nonoverlapping_roots", {1+Sqrt[x+y], 1+Sqrt[x+z]}, 2},
  {"atomic_overlap", {1+Sqrt[x], 1+Sqrt[x+y]}, 2},
  {"genuine_product_dependency",
    {1+Sqrt[x+y], 1+Sqrt[z], 1+Sqrt[(x+y)z]}, 2},
  {"overlap_with_product_dependency",
    {1+Sqrt[x+y], 1+Sqrt[x+y+z], 1+Sqrt[(x+y)(x+y+z)]}, 2},
  {"extracted_square_factor", {1+Sqrt[x^2(y+z)], 1+Sqrt[y+z]}, 1}
};

checkCase[{name_, alphabet_, expectedRoots_}] := Module[
  {result, rootCount, derivativeOK, pass},
  result = TimeConstrained[
    Check[SymbolBootstrap`Private`GenSqrtD[alphabet, "Verbose" -> False], $Failed],
    30, $TimedOut
  ];
  If[!MatchQ[result, {_?MatrixQ, _List, _List}],
    Print["FAIL: ", name, "; result=", result];
    Return[False]
  ];
  rootCount = Length[result[[3]]];
  (* Positive variables fix the square-root branches in these test inputs. *)
  derivativeOK = TimeConstrained[
    FullSimplify[
      And @@ Thread[Flatten[
        (result[[1]] /. SymbolBootstrap`Private`sqrt -> Sqrt) -
        D[alphabet, {result[[2]]}]/alphabet
      ] == 0],
      Assumptions -> x > 0 && y > 0 && z > 0
    ],
    30, False
  ];
  pass = rootCount === expectedRoots && TrueQ[derivativeOK];
  Print[If[pass, "PASS: ", "FAIL: "], name,
    "; roots=", rootCount, "; exact_dlog_check=", derivativeOK];
  pass
];

results = checkCase /@ cases;
Print["SUMMARY: ", Count[results, True], "/", Length[results], " passed"];
Quit[If[And @@ results, 0, 1]];
