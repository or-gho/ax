module type S = Interface.S

(* Two implementations of [S] are provided:
   - [Simple]: a linear scan over the route list. It is the default router
     used by [Core.App.create] and the reference implementation.
   - [Radix]: a segment trie. It is intended for larger route tables and is
     selected explicitly via [Core.App.create ~router].
   The two are kept outcome-identical; equivalence is verified by the
   QCheck oracle test in [test/test_router.ml]. *)

module Params = Params
module Path_pattern = Path_pattern
module Simple = Simple
module Radix = Radix
