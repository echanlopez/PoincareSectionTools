# Contributing to PoincareSectionTools

Contributions are welcome, provided they respect the mathematical and numerical principles of the project.

## Scope

We welcome contributions that:

- Fix bugs with a clear mathematical or numerical justification
- Improve accuracy, robustness or speed, with measurements before and after
- Add well-motivated examples or tests
- Improve the documentation

We generally do not accept:

- Purely stylistic changes
- Numerical shortcuts that hide errors
- Features unrelated to Poincaré sections of Hamiltonian systems

## Principles

- **The result says how reliable it is.** A list of roots is certified only by a valid interval enclosure.
- **An orbit remembers its system.** Functions that receive both check that they belong together.
- **Crossings are integrated once.** An analysis that needs only the crossings must not integrate.
- **No hidden messages.** A message is silenced only if the result already tells the same.
- **Changes of a method or of a default value need a comparison** that includes the Hénon-Heiles and the swing-spring systems.

## Workflow

1. Fork the repository and create a branch
2. Make the changes and add tests for them
3. Run all the tests: `wolfram -script PacletSource/Tests/RunTests.wl`
4. If a reference page changes, edit its text file in `docs/reference` and build it again
5. Open a pull request that explains why the change is correct

## Building the documentation

The reference pages, the guide, the tutorial and the notebook of examples are built from the text files of `docs/reference`. Every example is evaluated during the build.

```text
wolfram -script docs/reference/BuildPanels.wl
wolfram -script docs/reference/BuildReference.wl
wolfram -script docs/reference/BuildDocuments.wl
```

## License

By contributing, you agree that your contributions are released under the MIT License.
