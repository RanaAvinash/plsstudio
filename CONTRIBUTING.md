# Contributing to plsstudio

Thank you for helping. plsstudio is maintained by one person, so replies can take a few days.

## Reporting a problem or asking a question

Open an issue on GitHub. For a wrong or surprising result, please include:

- the plsstudio version (shown in the app's navigation bar, or `packageVersion("plsstudio")`),
- the model (save it as JSON or a `.plproj` project from the app) and, if you can share it, the data or a small example that shows the problem,
- what you expected, and where the expected value comes from (a book, a paper, or another program and its settings).

## Suggesting a feature

Open an issue that describes the analysis, a reference for the method, and, if possible, published values or another program's output to test against.

## Contributing code

1. Fork the repository and create a branch.
2. Add or change tests in `tests/testthat` for any change in results. New methods should be checked against published values or an established implementation.
3. Run the tests with `testthat::test_local()` and `plsstudio::pl_validate_reference()`.
4. Open a pull request that explains the change.

By contributing, you agree that your contribution is licensed under the GPL-3.

## Support

Help is given through GitHub issues on a best-effort basis. There is no paid support.
