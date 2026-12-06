"""Provision the benchmarked offline profile plus the scientific report requirements."""
from importlib import import_module

benchmark = import_module("windows-tex-benchmark")
benchmark.PACKAGES.extend(["booktabs", "mdwtools"])
benchmark.RESOURCES += ("booktabs.sty", "footnote.sty")
benchmark.main()
