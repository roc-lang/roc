# Offline inputs for builtin oracles

These are the original release archives. Their licenses and native library
notices are inside the archives. Keep them under test so the Zig compiler
package does not include them.

* [roc-star 0.10.0](https://github.com/lukewilliamboswell/roc-star/releases/tag/0.10.0) supplies the platform, including its native host.
* [rocsat 0.0.2](https://github.com/lukewilliamboswell/rocsat/releases/tag/0.0.2) is its only package dependency.

`<project>-<version>.patch`, where one exists, is applied to the sources the
runner extracts from that project's archive. It holds only what the sources
need to compile with this repository's `Builtin`.

* `roc-star-0.10.0.patch` gives `Binary.Format` and `SymbolicShape.Format` the
  format methods that write a container and read a tag one step at a time.

To upgrade, compare the release digests against the downloaded bytes, inspect
the package declarations and native library notices, update the pins and
application URLs, and rerun smoke with a fresh cache and no network access.
Commit the original archives without repacking them, and delete a patch the new
release makes unnecessary.
