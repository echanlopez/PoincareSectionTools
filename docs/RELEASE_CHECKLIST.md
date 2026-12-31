# Release checklist

## Versioning

- [ ] The version of `PacletSource/PacletInfo.wl`, `CITATION.cff`, `CHANGELOG.md` and the release notes is the same
- [ ] `AFFILIATIONS.md`: a row for the new release; no affiliations in `README.md`, `CITATION.cff`, `.zenodo.json` or the release notes
- [ ] The version matches the tag

## Code

- [ ] `PacletSource/Tests/RunTests.wl` passes in a clean kernel
- [ ] The scripts of `Validation` give the results that are stored next to them, except for the times, which depend on the computer
- [ ] Every public symbol has a usage message and a reference page
- [ ] No absolute local paths remain in sources, notebooks or results

## Documentation

- [ ] The pages were built again after the last change of the code
- [ ] The pictures of the pages and of the examples were looked at one by one
- [ ] `Examples/PoincareSectionTools_Examples.nb` evaluates in a clean kernel

## Build and installation

- [ ] `CheckPaclet` reports no issues
- [ ] `BuildPaclet` builds every page
- [ ] `PacletInstall` works with the file, and ``Needs["EChanLopez`PoincareSectionTools`"]`` gives no messages

## Release

- [ ] `git status` is clean and no private file is included
- [ ] The tag and the release exist, with the `.paclet` file attached
