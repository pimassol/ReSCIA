# Contributing

Please provide input domains, edit rules, the expected result and the actual
diagnostic status when reporting an issue. Use a small synthetic example.

```sh
R CMD build --no-build-vignettes .
R CMD check --no-manual ReSCIA_0.7.3.tar.gz
```

Preserve the distinction between validity, completed derivation, local cost
certificates and global optimality. Native-engine changes should pass the
existing exhaustive-oracle and regression suites.

Contributions use the project's GPL-3.0-or-later licence.
