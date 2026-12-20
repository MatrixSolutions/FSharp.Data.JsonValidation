# FSharp.Data.JsonValidation

[A nifty little DSL for validating JSON against expected schemas.](https://matrixsolutions.github.io/FSharp.Data.JsonValidation/)

## Installing

```nuget
PM> Install-Package FSharp.Data.JsonValidation
```

## Examples and Documentation

See the [Documentation](https://matrixsolutions.github.io/FSharp.Data.JsonValidation/) for examples and more info.


## Contributing

Contributions are welcome! Feel free to open issues, submit PRs, fork, etc!

### Prerequisites

The project targets .NET Framework 4.5 and uses [FAKE](http://fsharp.github.io/FAKE/) and [Paket](https://fsprojects.github.io/Paket/) to build. You will need:

 * On Windows: Visual Studio or the .NET Framework SDK with F#.
 * On macOS and Linux: [Mono](http://www.mono-project.com/download/) with F#.

The build scripts download the build tools and restore NuGet packages automatically on first run.

### Building

Build the library and tests:

    ./build.sh Build

On Windows, use `build.cmd` in place of `./build.sh`:

    build.cmd Build

Running the build script without a target executes the full build, including tests, documentation generation and NuGet packaging. The available targets are defined in `build.fsx`.

You can also open and build `FSharp.Data.JsonValidation.sln` in Visual Studio.

### Running tests

Run the test suite:

    ./build.sh RunTests

The tests are NUnit tests located in `tests/FSharp.Data.JsonValidation.Tests`.

### Building the documentation

The documentation sources are in `docsrc/content` and are rendered into `docs` using [FSharp.Formatting](http://fsprojects.github.io/FSharp.Formatting/).

Build the documentation and API reference:

    ./build.sh GenerateDocs

While editing the documentation, regenerate it with:

    ./build.sh GenerateHelp

To automatically rebuild the documentation when files in `docsrc/content` change:

    ./build.sh KeepRunning

### Cleaning

Remove build outputs:

    ./build.sh Clean

Note that this also deletes the generated `docs` directory, which is committed to the repository. Regenerate it with `./build.sh GenerateDocs` or restore it with git.

## Built By

### [Matrix Solutions](http://www.matrixformedia.com/)
![Matrix Solutions Logo](./docsrc/files/img/logo-matrix-gray.png)
