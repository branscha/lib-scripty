# AGENTS.md

## Project Overview

Scripty is an embeddable scripting/command language interpreter written in Java. It provides an extensible command language that applications can embed (REPLs, configuration scripts, automation, builder DSLs). By default only the language syntax and control structures are available; all other commands are opt-in via command libraries.

- **Language:** Java 21 (compiled with `--release 21` via `maven.compiler.release`)
- **Build tool:** Maven
- **License:** MIT (license header block at the top of every source file)
- **Group/artifact:** `branscha:scripty`

## Build and Test

```bash
# Full build with tests
mvn clean install

# Run tests only
mvn test

# Compile without tests (quick check)
mvn clean compile

# Run a single test class
mvn test -Dtest=TestMathLibrary

# Run the demo GUI REPL
mvn exec:java -Dexec.mainClass="branscha.scripty.ScriptyAutoRepl"

# Run the demo text REPL
mvn exec:java -Dexec.mainClass="branscha.scripty.ScriptyAutoRepl" -Dmode=text
```

There is no dedicated lint/format tool configured; keep code style consistent with surrounding code (4-space indent, MIT license header, Javadoc on public APIs).

## Branching

- `develop` is the working branch; `master` receives merges from `develop`.
- Do your work on `develop` (or feature branches merged into `develop`).

## Project Layout

```
src/main/java/branscha/scripty/
    annot/     Annotations (@ScriptyCommand, @ScriptyLibrary, @ScriptyArg, ...) used to declare command libraries
    cmdlib/    Built-in command libraries (Math, String, Map, File, Debugger, ...), see docs/cmdlib-*.md
    parser/    Core interpreter: Parser, Eval (ClassicEval/ModularEval), Command/CommandRepository, Context, Lambda, Pair
    repl/      REPL engine and extension repository builder
    spec/      Argument/type/mapping specifications
        args/  Argument lists (fixed, named, optional, varargs)
        map/   Result/injection mappings
        type/  Type specs (BigDecimalType, IntegerType, StringType, OrType, ... types used in @ScriptyArg)
src/main/resources/  Sample .lsp scripts
src/test/java/      JUnit 4 + Mockito tests (tests live next to the code they test, in mirrored packages)
docs/               User documentation: cmdlib-*.md per library, man-*.md for syntax/embedding/extension
design/             Design artifacts (scripty-design.eap)
```

## Key Concepts and Conventions

- **Command libraries:** a library is a class annotated with `@ScriptyLibrary(name=..., type=ScriptyLibraryType.STATIC|INSTANCE|AUTO)` whose methods carry `@ScriptyCommand(name=..., description=...)`. Libraries are explicitly registered by the embedding application (e.g. `repl.addLibraryClasses(...)` or `scripty.addLibraryClasses(...)`).
- **Argument specs:** declared per command with `@ScriptyNamedArgLists` (std/var arg lists) and `@ScriptyArg(name=..., type=...)`. Type names refer to `TypeSpec` implementations in `spec/type` (e.g. `"BigDecimal"`, `"Any"`, `"Integer:range"`).
- **Errors:** commands throw `CommandException`/`ExtensionException`/`ProcessorException`. Error messages in libraries follow the pattern `LibraryName/NNN: message` (see e.g. `MathLibrary.ERR010`).
- **New command library:** add the class under `cmdlib/`, add a matching `docs/cmdlib-<name>.md` document, link it in `README.md` under "Available Libraries", and add tests under `src/test/java/branscha/scripty/cmdlib/`.
- **Tests:** JUnit 4 (`org.junit.Test`, `@Before`), assertions mostly via `junit.framework.TestCase.*`. Test classes named `Test<Subject>` or `<Subject>Test` (both patterns exist). A typical library test instantiates `ScriptyStreamProcessor`, registers the library, and evaluates expressions with it.
- **Lisp resources:** `.lsp` files in `src/main/resources` are demo/utility scripts loaded by the Load library.

## Documentation

User-facing docs live in `docs/` as Markdown. When changing command behavior, update the corresponding `docs/cmdlib-*.md`; when changing the language or embedding API, update `docs/man-scripty-syntax.md` or `docs/man-embedding-scripty.md`.
