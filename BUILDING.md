# Building webforJ from Source

This document describes how to clone, build, test, and locally install the **webforJ** framework from its official GitHub repository.

## Prerequisites

Ensure the following tools are installed and available on your `PATH`:

* **Git:** To clone the repository.
* **Mise:** To manage Java and Maven versions.

Verify your environment before starting:

```bash
git --version
mise --version
```

## 0. Clone the Repository

Clone the source code from GitHub and enter the project root directory:

```bash
git clone https://github.com/webforj/webforj.git
cd webforj
```

## 1. Install Java and Maven

The `mise.toml` file in the root of the repository specifies the required versions of Java and Maven for building the project. Install the specified versions to ensure compatibility with the build process using command:

* `mise install`

Verify your environment before starting:

```bash
java -version
mvn -version
```

## 2. Full Build and Local Installation

To compile all modules, execute the JUnit test suite, run static analysis/formatting checks, and install the snapshot artifacts into your local Maven repository (`~/.m2`):

```bash
mvn clean install
```

### Fast Build (Skip Tests)

If you want to compile and package the JARs quickly without running tests:

```bash
mvn clean install -DskipTests
```

## 3. Incremental Module Builds

`webforj` is a multi-module Maven project (containing modules such as `webforj-foundation`, `webforj-data`, `webforj-kotlin`, `webforj-plugins`, `webforj-bom`, etc.). After performing at least one full `mvn clean install` at the root, you can rebuild individual modules:

```bash
# Build and install a single module
mvn -pl <module-name> clean install

# Build a module along with any upstream modules it depends on
mvn -pl <module-name> -am clean install
```

Replace `<module-name>` with the target directory name (for example, `webforj-foundation`).

## 4. Code Formatting and Quality Checks

The repository enforces code formatting and static analysis rules during the build lifecycle:

* **Spotless:** Enforces formatting across Java and Kotlin source files.
* **Checkstyle:** Validates Java code style conventions.

If a build fails due to formatting violations, automatically format the codebase before re-running verification:

```bash
# Apply formatting across all modules
mvn spotless:apply

# Apply formatting to a specific module
mvn -pl <module-name> spotless:apply
```

## 5. Using Local Snapshot Builds in an Application

To test your locally built framework changes inside a webforJ application:

1. Check the root `pom.xml` in the cloned `webforj` repository for the current project `<version>` (for example, `26.10-SNAPSHOT`).
2. Update the `<webforj.version>` property (or dependency version) in your test application's `pom.xml` or `build.gradle(.kts)` to match that snapshot version.
3. Ensure Maven or Gradle resolves dependencies from your local Maven repository (`mavenLocal()` in Gradle).