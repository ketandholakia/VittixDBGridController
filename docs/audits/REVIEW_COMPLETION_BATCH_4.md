# Review completion batch 4: native client numeric filtering

2026-12-01, Asia/Calcutta. Continues the full review; release remains NO-GO.

Standard stored integral/BCD/FMTBCD relational and range predicates now use
validated native values and exact decimal operands in both numeric modes. A mode
switch cannot silently restore wrong native identities. Numeric equality and
string operations still use display semantics. In default mode, custom display
callbacks keep their observable invocation while native arithmetic determines
the numeric result. Floating/Currency and unproven custom/derived legacy sources
remain outside the native exact source contract.

Invalid native numeric operands raise EVittixExactFilterError, detach the failed
filter and latch its error until successful reapply. ApplyFilter validates the
selected view even for lazily evaluated datasets. Strict source/unknown-field
requirements of explicit exact mode remain as before. The default property value,
operator ordinals, saved expressions and DFM/layout schemas do not change.

The same independent signed integer/decimal identity and aggregate tests now
exercise exact and default modes on ClientDataSet and FDMemTable. New fractional
thresholds distinguish integer 1 from both adjacent 28-place decimal operands;
invalid installation checks explicit failure and recovery. Historical differential
tests now expect validation errors for invalid native numeric syntax, and
diagnostics distinguish native exact comparisons from Currency approximations.

The complete Delphi 12 matrix passes **747 discovered / 745 passed / 2 ignored**,
zero failures/errors/reported leaked tests in all four configurations, 12 actual
Firebird cases each and 20 clean rebuilds. Original production source with the
same revised tests reproduces **59 failures and zero errors**. Each of those case
names passes in all four after runs. Before and after processes were serialized.

[Captured evidence](evidence/review-completion/batch4/comparison.json) retains raw
before XML/build/test logs, after source hashes, XML, build/test logs and actual
Firebird availability records. Some failing cases are diagnostics or validation
contract assertions, rather than separate financial wrong-result defects.
Server numeric binding and controller reapply/publication work follow in batch 5;
this batch's Firebird cases do not claim that later implementation.
