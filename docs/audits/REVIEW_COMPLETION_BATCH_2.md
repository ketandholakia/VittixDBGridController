# Review completion batch 2: selection arithmetic

2026-12-01, Asia/Calcutta. Continues batch 1 under the user's full-completion
direction. This is partial progress, not financial release clearance.

The aggregation engine's typed legacy accumulation is now a shared static method.
Footer selection uses the same checked integral/Currency/BCD arithmetic instead
of its separate unchecked sums and BCD-to-Double conversion. Numeric coverage now
includes all integral types, Single and Extended. Selected counts exclude NULL.

Exact selection bypasses legacy arithmetic, so high-scale native BCD and promoted
integer sums do not fail in the checked legacy pass first. It applies the same
native stored numeric source predicate as the main engine: unproven Currency,
custom and derived numeric getters are Unsupported. Nonnumeric selected values
use COUNT. No public record layout, enum ordinal or persisted default changes.

The complete sequential Delphi 12 matrix passes **731 discovered / 729 passed /
2 ignored**, with zero failures/errors/reported leaked tests in all four
Win32/Win64 Debug/Release configurations, 12 actual Firebird cases each and
20 successful clean rebuilds. Twelve new cases exercise both containers and
legacy integer/Currency overflow, legacy decimal rejection, exact native decimal
precision, exact Currency source rejection and promoted exact integer selection.

The same revised tests rebuilt against original `fe19d92` production source
reproduce **31 failures, zero errors**. Every failing case passes in all four final
configurations. [Evidence](evidence/review-completion/batch2/comparison.json)
includes shared test hashes, raw XML/logs and the source-hash/build manifest.
An earlier overlapping before/after attempt interfered through shared test
clipboard/INI state; those runs are excluded. Final evidence is sequential.

Server aggregate mapping, legacy local/server numeric filtering and numeric
footer formatting remain open. A standalone compiler probe confirms that the
current Variant-to-FormatFloat path rounds `9007199254740993` to
`9,007,199,254,740,992` on both platforms. It is a display defect independent of
correct accumulator storage. The native FormatBcd candidate preserves the digits
in the compiler probe; production correction and regressions remain next work.
