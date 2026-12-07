# Emacs Agent Notes

## Java LSP

- Java projects using `.envrc` and `envrc-mode` can override Emacs-wide `JAVA_HOME` on a per-project basis.
- For Java projects, keep these in sync:
  - the project toolchain in `app/build.gradle.kts`
  - the project shell JDK in `flake.nix`
  - the Gradle wrapper in `gradle/wrapper/gradle-wrapper.properties`
- Do not change only one of those three. A mismatched JDK or wrapper can make JDT LS attach without importing the project, which looks like "LSP is on but diagnostics and completion are empty".

## Known Good Setup

- `java-ts-mode` is used for `.java` buffers.
- `eglot-java` must be registered for `java-ts-mode`, not only `java-mode`.
- `envrc-global-mode` means the live buffer environment matters. Always inspect `JAVA_HOME` inside the Java buffer, not only in the parent Emacs process.

## Recovery Steps

When Java LSP is attached but gives no diagnostics or completion:

1. Check the project buffer environment:
   - `M-: (getenv "JAVA_HOME")`
   - `M-: (bound-and-true-p envrc-mode)`
2. Verify the project CLI outside Emacs:
   - `direnv exec . java -version`
   - `direnv exec . ./gradlew help`
3. If the Java version changed, reload the project env:
   - `M-x envrc-reload`
4. Restart the Java server:
   - `M-x eglot-shutdown`
   - `M-x eglot`
5. If Gradle import still fails after a Java version change, clear generated state:
   - project `.gradle/configuration-cache`
   - Gradle `groovy-dsl` and `kotlin-dsl` caches
   - `.emacs.d/eglot-java-eclipse-jdt-cache/<project-hash>`
   - stop Gradle daemons with `./gradlew --stop`

## Upgrade Rule

- Before raising Java, verify the target Gradle version supports running on that JDK.
- Safe cutover order:
  1. upgrade the Gradle wrapper
  2. upgrade the project toolchain
  3. upgrade the project shell JDK
  4. verify `./gradlew help`
  5. reload `envrc`
  6. restart Eglot

## Emacs Performance Debugging

- First classify the latency:
  - startup
  - first command after startup
  - steady-state command
  - save path
  - redisplay or UI
- Before changing config, gather:
  - the exact command that feels slow
  - whether restart is required to reproduce
  - `*Messages*` output immediately after reproduction
  - an interactive profiler capture
- Do not trust batch Emacs measurements alone for deferred packages or UI-heavy paths.
  Batch can miss:
  - deferred package initialization
  - buffer-local hooks installed at runtime
  - redisplay costs
  - mode-specific interactive behavior
- For editor or local tooling bugs, prefer live-session evidence over batch reproduction.
- If profiler output is too coarse, add a narrow interactive timing helper for the exact command path before making more config edits.
- Distinguish startup cost, first-use cost, and steady-state cost explicitly. Do not collapse them into a single "slow" symptom.
