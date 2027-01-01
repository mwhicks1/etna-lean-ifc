import Basalt.PBT.Property
import EtnaLean.Runner
import EtnaLean.IFC.Props
import BasaltIFC.Gen
import BasaltIFC.Naive
/-!
# ETNA IFC: the workload's property as a Basalt property

As etna-lean-systemf's `BasaltSystemF.Props`: `property gV f` draws the one `Variation SState`
argument from `gV`, then evaluates the workload's property `f` (a field of `Props`): `none` is
`assume false` (a discard), `some b` is `check b`. A failure's message is the JSON array of the
input's `repr`, written as `Etna.runMain` writes its `counterexample`.
-/

namespace BasaltIFC
open IFC Basalt.PBT

/-- A Basalt variation generator, usable at any interpretation. -/
abbrev VariationGen := (G : Type → Type) → [Gen G] → G (Variation SState)

/-- A strategy: a named variation generator, and the `size` the runner reports for it. -/
structure Strategy where
  name : String
  gen : VariationGen
  size : Nat

/-- The size `basaltVariationSized` runs at: at size 2 the generator's maxima are `bespoke`'s
constants (`BasaltIFC.Gen`). -/
def sizedSize : Nat := 2

def basaltVariationSized : Strategy :=
  ⟨"basaltVariationSized", fun G _ => (genVariationSized : WithSize G (Variation SState)).run sizedSize,
    sizedSize⟩

/-- `basaltVariationSized` with the instruction drawn naively (`BasaltIFC.Naive`). -/
def basaltNaiveInstr : Strategy :=
  ⟨"basaltNaiveInstr", fun G _ => (genVariationNaiveSized : WithSize G (Variation SState)).run sizedSize,
    sizedSize⟩

def strategies : List Strategy := [basaltVariationSized, basaltNaiveInstr]

/-- With `BASALT_DESCRIBE` set, every test fails with `<pass|fail|discard> <inputs>`, so that a
replay by Basalt's `measure` backend reports every test's inputs, not only a failing one's. -/
initialize describeMode : Bool ← return (← IO.getEnv "BASALT_DESCRIBE").isSome

/-- The property's result as a Basalt test: `none` discards, `some b` checks `b`. -/
def verdict [Gen G] (r : Option Bool) (inputs : Unit → List String) : PropM G Unit :=
  let shown (_ : Unit) : String := "[" ++ ", ".intercalate ((inputs ()).map Etna.jsonStr) ++ "]"
  if describeMode then
    let tag := match r with | none => "discard" | some true => "pass" | some false => "fail"
    throw (.fail s!"{tag} {shown ()}")
  else match r with
  | none => assume false
  | some b => check b ⟨shown⟩

/-- The property `f` as a Basalt property, its one argument drawn from `gV` (and nothing else
drawn, so the runner can draw the input again from the same state to shrink it). -/
def property (gV : VariationGen) (f : Variation SState → Option Bool) : Property := fun G _ => do
  let v ← generate (gV G)
  verdict (f v) fun _ => [reprStr v]

/-- One variant's properties `p`, by name. -/
def props (p : Props) : List (String × (Variation SState → Option Bool)) :=
  [("SSNI_smart", p.SSNI_smart)]

end BasaltIFC
