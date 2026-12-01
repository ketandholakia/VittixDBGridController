# B8.0 focused B7 reconciliation

Starting commit: `8853dd2f3ea9c762797f11db99bc64ec42942f91`.

The unknown-provider fixture stored `FProvider` as a borrowed
`TVittixFireDACProvider` object pointer. Replacing `Controller.Provider` releases
its owning interface; no other owning reference existed. Restoring that raw
pointer therefore dereferenced a destroyed provider. The regression now retains
`Original: IVittixDataProvider` across the swap and restores it before releasing
the reference. No controller reference-counting change is needed.

The regression also previously forced `MarkExactProviderUnsupported` itself.
That concealed a production error: `ServerAggregateRefresh` returned False after
publishing unsupported, permitting `Refresh` to overwrite it with client results.
Unsupported is now a completed provider result. The test asserts the production
result directly, then restores the retained FireDAC provider and checks recovery.

Win32 Release compiled and ran the restored sequence without an AV. The only
failure in the 627-test inherited B8 suite was the unfinished Firebird exact
filter test (expected three identities, observed four). Final four-configuration
rebuild provenance is recorded in the B8 implementation audit after completion.
The final builds include commit 8853dd2's Firebird assertions. Win64 environment
notices must be counted separately from executed integrations.

All five B7 legacy financial release blockers remain open in legacy mode:
unchecked Int64 SUM wraparound, high-scale decimal loss, floating-backed Currency
loss, LargeInt filtering beyond 2^53 and decimal relational filtering loss.
Opt-in exact modes do not resolve those legacy defects.
