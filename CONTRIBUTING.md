# Contributing to SimplestEquation

A useful first contribution is a small equation with a known solution. Include the input, parameter restrictions and expected residual. If a candidate fails, show where the computed result differs from the expected one. A reproducible example is useful even without a fix.

## Start without a Wolfram license

Fork the repository, clone your fork and create a branch. Follow the [virtual environment instructions](README.md#quick-start), then run these commands from the repository root with the environment active.

```bash
python -m pip install -e ".[dev]"
python -m ruff check src tests
python -m pytest -m "not wolfram"
```

| Area | Start here | Check |
| --- | --- | --- |
| Python API, CLI and input handling | [Python package](src/simplest_equation/) | [Unit tests](tests/test_unit.py) |
| Sample problems | [Example definitions](src/simplest_equation/examples.py) | `sem examples` |
| Symbolic solver | [Wolfram kernel](SimplestEquation/Kernel/) | [Integration tests](tests/test_wolfram_integration.py) |
| Documentation | [User guide](docs/user-guide.md) | Run the changed example |

## Check symbolic changes

With an activated Wolfram Engine or Mathematica 14+ and WolframScript on PATH, run the following locally. Public CI runs Python checks and builds the distributions. It skips the licensed runner.

```bash
sem doctor
python -m pytest -m wolfram
wolframscript -file scripts/test-new-core.wls
```

## Submit a pull request

Describe one change, include a regression test for behavior changes and list what you ran. Mention any checks you skipped. For new solution families, include a direct substitution check and identify singular cases. For a larger API change, open an issue first so others can discuss the example and expected behavior.

To regenerate the README banner, install NumPy and Matplotlib in a separate Python environment and run `python scripts/plot-banner.py`. Each line shows the same modified KdV breather at a different time.
