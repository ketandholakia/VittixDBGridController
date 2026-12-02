# Review completion batch 3: native numeric footer formatting

2026-12-01, Asia/Calcutta. Full review work remains active.

Native numeric footer formatting now preserves integral, Currency and FMTBCD
Variants before applying masks. It converts integral/Currency values to native
BCD through exact integer/Currency text, uses native BCD directly where present,
and applies FormatBcd. Approximate floating values keep FormatFloat. The dataset
footer and legacy selection footer use this shared path. Exact decimal SUM/AVG
continues to preserve its complete native decimal text as before.

The old Variant-to-FormatFloat path displays integer `9007199254740993` as
`9,007,199,254,740,992` on both tested architectures. Currency/native decimal
custom masks can also lose low digits. Eight independent regressions cover
legacy/exact integer SUM/MIN/MAX and decimal masks, including the literal
`549755813888.0003` expectation.

Final Delphi 12 verification: **739 discovered, 737 passed, 2 inherited ignores**
in each Win32/Win64 Debug/Release configuration, zero failures/errors/reported
leaked tests, 12 actual Firebird cases in each, and 20 successful clean rebuilds.
The same revised tests against original `fe19d92` production source reproduce
**39 failures and zero errors**. All 39 case names pass in all four after runs.
Before/after test processes ran sequentially.

[Evidence and provenance](evidence/review-completion/batch3/comparison.json)
includes shared test hashes, before XML/build/test logs and the after source-hash
manifest, test XML, actual Firebird availability and build logs. No production
release, server arithmetic fix, numeric filtering fix or full review completion
is claimed. Custom formatting events remain application-controlled, and
approximate aggregate values cannot regain source digits through formatting.
