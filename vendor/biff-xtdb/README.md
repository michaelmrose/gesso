# Temporary Biff XTDB compatibility dependency

Sources are copied from the supplied `com.biffweb/xtdb` 2.0.0 JAR
(SHA-256 `2e494a62b6a32787a07522e72058286cec0960050e6dc545157fa6e8c59b3c53`),
under the upstream MIT license. `impl/tx.clj` is modified: asynchronous
submission uses the public XTDB 2.2.1 API and obtains the matching await token
on the same connection. `impl/kv.clj` and `impl/system.clj` prepare and
verify the KV table before opening the pool or exposing the handlers. An
incomplete existing table requires explicit migration, and failed startup
closes acquired resources. Biff core, FX, graph and the other adapter dependencies
remain at the existing resolved versions. No namespace monkeypatch or duplicate
JAR is used. Biff 2.0.7 upstream still calls the removed protocol function.

This source dependency is for migration/testing, not a qualified provider JAR
or a publishable Maven dependency. Do not release Gesso until it is replaced
by a separately published, qualified adapter (preferably upstream). Retain the
old provider identity pins; they must not qualify this replacement. Other Biff
behavior, including remote storage and general application schema startup, remains to be checked.
The upstream 2.0.7 Nippy security update is not included in this narrow patch;
review that dependency before release.
