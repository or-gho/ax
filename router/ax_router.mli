module type S = Interface.S

(* Two implementations of [S] are provided:
   - [Simple]: a linear scan over the route list; the reference implementation.
   - [Radix]: a persistent segment trie used by [Ax_core.App].
   The two are kept outcome-identical; equivalence is verified by the
   QCheck oracle test in [test/test_router.ml]. *)

module Params = Params
module Path_pattern = Path_pattern
module Simple = Simple
module Radix = Radix
