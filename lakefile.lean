import Lake
open Lake DSL

/-- Set by a fuzz build (`basalt/`'s `basalt_fuzz`, built by Basalt's `fuzz-run/build.sh`): this
package is the code under test, so its C carries SanitizerCoverage (and Basalt's `nat_hook.h`, for
`--cmp`), and it builds in `.lake/build-fuzz`, apart from the ordinary build that `etna` uses. -/
def fuzz : Bool := (get_config? fuzz).isSome

def fuzzFlags : Array String :=
  if fuzz then #["-O1", "-fsanitize=fuzzer-no-link"] ++
    (match run_io (IO.getEnv "BASALT_NAT_HOOK") with
     | some h => #["-include", h]
     | none => #[]) ++
    (match run_io (IO.getEnv "FUZZ_SANCOV_IGNORELIST") with
     | some f => #[s!"-fsanitize-coverage-ignorelist={f}"]
     | none => #[])
  else #[]

package «etna-lean-ifc» where
  buildDir := if fuzz then ".lake" / "build-fuzz" else defaultBuildDir

require «etna-lean-lib» from git "https://github.com/alpaylan/etna-lean-lib" @ "2b07cafe303a10f11518c58ab7f6f67503208d73"

/-- The IFC workload: the machine, the rule table with its mutants (marauders variations), the
property, the strategies, and the runner's workload value. -/
@[default_target] lean_lib EtnaLean where
  roots := #[`EtnaLean.IFC.Labels, `EtnaLean.IFC.Instructions, `EtnaLean.IFC.Utils,
    `EtnaLean.IFC.Rules, `EtnaLean.IFC.Memory, `EtnaLean.IFC.Machine, `EtnaLean.IFC.Impl, `EtnaLean.IFC.Indist, `EtnaLean.IFC.Reachability, `EtnaLean.IFC.SSNI, `EtnaLean.IFC.Shrinking, `EtnaLean.IFC.Props, `EtnaLean.IFC.Spec,
    `EtnaLean.IFC.Strategies, `EtnaLean.IFC.Registry]
  moreLeancArgs := fuzzFlags

/-- The ETNA runner: `lake exe etna IFC active <property|all> <strategy> [options]`. -/
@[default_target] lean_exe etna where
  root := `Main
