import BasaltIFC.Gen
/-!
# ETNA IFC: a weaker variation generator (naive instructions)

`genVariationSized`'s states and variations, with the instruction drawn without looking at the
state: one of the 20 instructions uniformly, its registers uniform indices, its integers and labels
as `genVariationSized` draws them. The instruction is the only weakened part, as in the
generator ladder of Hriţcu et al. ("Testing noninterference, quickly"), so an instruction that cannot
step (a non-pointer register where a pointer is needed, `BRet` with no stack frame, `Halt`) is a
discard rather than a test.
-/

namespace BasaltIFC
open IFC Label Instr Value Atom Ptr_atom Pointer StackFrame Stack SState Variation
open IFC.Strategies (Info)

/-- An instruction for a state with `regs` registers, uniformly over the constructors. -/
def genInstrNaive [Gen G] (n : Nat) (regs : Nat) : G Instr :=
  let r := genIndex regs
  oneOf! [
    fun _ => do let k ← chooseInt (-(5 * n : Int)) (5 * n) (by omega); Put k <$> r,
    fun _ => do let a ← r; Mov a <$> r,
    fun _ => do let a ← r; Load a <$> r,
    fun _ => do let a ← r; Store a <$> r,
    fun _ => do let a ← r; Write a <$> r,
    fun _ => do let o ← genBinOpT; let a ← r; let b ← r; BinOp o a b <$> r,
    fun _ => pure Nop,
    fun _ => pure Halt,
    fun _ => Jump <$> r,
    fun _ => do let k ← chooseInt (-1) 2; BNZ k <$> r,
    fun _ => do let a ← r; let b ← r; BCall a b <$> r,
    fun _ => pure BRet,
    fun _ => do let a ← r; Lab a <$> r,
    fun _ => PcLab <$> r,
    fun _ => do let l ← genLabel; PutLab l <$> r,
    fun _ => do let a ← r; let b ← r; Alloc a b <$> r,
    fun _ => do let a ← r; PGetOff a <$> r,
    fun _ => do let a ← r; let b ← r; PSetOff a b <$> r,
    fun _ => do let a ← r; MSize a <$> r,
    fun _ => do let a ← r; MLab a <$> r]

/-- `genVariation` with `genInstrNaive` for `genInstr`. -/
def genVariationNaive [Gen G] (n : Nat) : G (Variation SState) := do
  let frameCount ← chooseNat 1 (max 1 n) (Nat.le_max_left _ _)
  let (m0, dfs) ← genFrames n frameCount (Memory.empty Atom, [])
  let codeLen ← chooseNat 1 (max 1 n) (Nat.le_max_left _ _)
  let regCount ← chooseNat 1 (max 1 (5 * n)) (Nat.le_max_left _ _)
  match dfs with
  | (dflt, _) :: _ =>
    let inf : Info := ⟨dflt, codeLen, dfs, regCount⟩
    let pc ← genPC inf
    let regs ← genRegisters n inf
    let stk ← genStack n inf
    let m ← genFrameContents n inf m0
    let i ← genInstrNaive n regCount
    let st := St (List.replicate codeLen i) m stk regs pc
    let obs ← genLabel
    let st' ← genVaryState n obs inf st
    return Var obs st st'
  | [] => pure (Var bot IFC.Strategies.failed_SState IFC.Strategies.failed_SState)

def genVariationNaiveSized [Gen G] [Sized G] : G (Variation SState) :=
  Sized.sized genVariationNaive

end BasaltIFC
