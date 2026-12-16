"""Programmatic SDK readers can resolve public annotations outside a host."""

import ast
import inspect
from functools import cached_property
from pathlib import Path
from typing import get_type_hints

import blockether.vis as vis
import pytest
from blockether.vis import activity, aio, types, ui


def _members(obj):
    for name in dir(obj):
        if not name.startswith("_") or name in {"__init__", "__call__"}:
            member = inspect.getattr_static(obj, name)
            if isinstance(member, (staticmethod, classmethod)):
                member = member.__func__
            elif isinstance(member, property):
                member = member.fget
            elif isinstance(member, cached_property):
                member = member.func
            yield name, member


def _public_callables(module):
    for name in module.__all__:
        obj = getattr(module, name)
        if inspect.isclass(obj) or inspect.isfunction(obj):
            yield name, obj
        if inspect.isclass(obj):
            for member_name, member in _members(obj):
                if inspect.isfunction(member):
                    yield f"{name}.{member_name}", member
        elif type(obj).__module__ == module.__name__ and not inspect.isroutine(obj):
            for member_name, member in _members(obj):
                if inspect.isfunction(member):
                    yield f"{name}.{member_name}", member
                elif type(member).__module__ == module.__name__:
                    for child_name, child in _members(member):
                        if inspect.isfunction(child):
                            yield f"{name}.{member_name}.{child_name}", child


@pytest.mark.parametrize("module", [vis, activity, aio, types, ui])
def test_public_annotations_resolve_at_runtime(module):
    failures = {}
    for name, obj in _public_callables(module):
        try:
            get_type_hints(obj)
        except (NameError, TypeError) as error:
            failures[name] = str(error)
    assert not failures


@pytest.mark.parametrize("module", [vis, activity, aio, types, ui])
def test_wildcard_import_does_not_require_an_extension_host(module):
    namespace = {}
    exec(f"from {module.__name__} import *", namespace)
    namespace.pop("__builtins__")
    assert namespace.keys() == set(module.__all__)
    assert "cast" not in namespace


def _class_annotations(cls):
    for node in cls.body:
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
            spec = node.args
            params = [*spec.posonlyargs, *spec.args, *spec.kwonlyargs]
            params += [p for p in (spec.vararg, spec.kwarg) if p]
            yield from (p.annotation for p in params if p.annotation)
            if node.returns:
                yield node.returns
        elif isinstance(node, ast.AnnAssign):
            yield node.annotation


def test_class_annotations_do_not_name_a_member_of_the_class():
    # A method `list` hides the builtin in the class scope: pdoc and Python 3.14
    # then read `list[X]` as the method, and the reference loses the type.
    source = Path(vis.__file__).parent
    shadowed = []
    for path in sorted(source.rglob("*.py")):
        for cls in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
            if not isinstance(cls, ast.ClassDef):
                continue
            members = {
                node.name
                for node in cls.body
                if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef))
            }
            for annotation in _class_annotations(cls):
                for node in ast.walk(annotation):
                    if isinstance(node, ast.Name) and node.id in members:
                        shadowed.append(
                            f"{path.name}:{node.lineno} {cls.name}.{node.id}"
                        )
    assert not shadowed
