# Temporary Biff XTDB compatibility dependency

Sources are copied from the supplied `com.biffweb/xtdb` 2.0.0 JAR
(SHA-256 `2e494a62b6a32787a07522e72058286cec0960050e6dc545157fa6e8c59b3c53`),
under the upstream MIT license. `impl/tx.clj` is modified: asynchronous
submission uses the public XTDB 2.2.1 API and obtains the matching await token
on the same connection. `impl/kv.clj` and `impl/system.clj` prepare and
verify the KV table before opening the pool or exposing the handlers. An
incomplete existing table requires explicit migration, and failed startup
closes acquired resources. Biff core, FX and graph now request 2.0.7, and Nippy requests 3.10.0,
matching the root dependency declarations. The adapter source remains unchanged.
Runtime compatibility and the new resolved artifacts still require verification. No namespace monkeypatch or duplicate
JAR is used. Biff 2.0.7 upstream still calls the removed protocol function.

This source dependency is for migration/testing, not a qualified provider JAR
or a publishable Maven dependency. Do not release Gesso until it is replaced
by a separately published, qualified adapter (preferably upstream). Retain the
old provider identity pins; they must not qualify this replacement. Other Biff
behavior, including remote storage and general application schema startup, remains to be checked.
The Biff 2.0.7 / Nippy 3.10.0 dependency bump is experimental; it does not
qualify the adapter or establish security of all application deserialization paths.
