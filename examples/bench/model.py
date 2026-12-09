"""The model every suite builds and every system emits; see suites.py."""

from dataclasses import dataclass


class Var(str):
    pass


@dataclass
class Model:
    facts: list
    rules: list
    query: tuple
    types: dict
