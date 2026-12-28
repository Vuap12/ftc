"""
The derived types of the sources, and which bindings a **Receiver** may run.

Each type is known by its definition. Two scopes may define types of one name,
and a USE statement may rename one.
"""

from __future__ import annotations

import re
from collections.abc import Iterable, Iterator, Mapping, Sequence
from dataclasses import dataclass, field
from typing import NamedTuple

from fparser.two.utils import Base, walk

from compiler.frontend.syntax import (
    SpecificBinding,
    find_part,
    get_extended_type,
    kind_of,
    list_children,
    read_generic_binding,
    read_specific_binding,
    require_part,
)
from compiler.resident.names import VisibleNames
from compiler.resident.routines import (
    Declaration,
    normalize,
    read_declarations,
)

# The type spec of an object of a derived type, in normalized text, with the
# keyword and the name of the type: ``class(grid)``.
_DERIVED = re.compile(r"(type|class)\((\w+)\)")


# Compared by identity: each binding statement is one binding.
@dataclass(frozen=True, eq=False)
class TypeBinding:
    """A specific binding, and the type definition that writes it."""

    owner: SourceType
    syntax: SpecificBinding
    private: bool

    @property
    def deferred(self) -> bool:
        """Tell whether only an extension gives the binding a routine."""
        return "deferred" in self.syntax.attributes

    def overrides(self, inherited: TypeBinding) -> bool:
        """
        Tell whether this binding surely replaces an inherited one of its name.

        A PRIVATE binding is accessible only in its own module. Elsewhere the
        standard makes the same name another binding, and GNU Fortran still
        overrides it: either may run.
        """
        return (
            not inherited.private
            or self.owner.lookup.chain[-1] is inherited.owner.lookup.chain[-1]
        )


# Compared by identity, as its definition is.
@dataclass(eq=False)
class SourceType:
    """A derived type that a source defines."""

    definition: Base

    # The names that its scope sees, which its declarations use.
    lookup: VisibleNames

    # As the EXTENDS attribute writes it, also the name of the parent component.
    parent_name: str | None

    # None where the sources do not show it.
    parent: SourceType | None = None

    # The types that extend it directly, and those that may.
    extensions: list[SourceType] = field(default_factory=list)

    # By their names, for this definition alone.
    specifics: dict[str, TypeBinding] = field(default_factory=dict)

    # The specific bindings that each generic name lists here.
    generics: dict[str, list[str]] = field(default_factory=dict)

    components: Mapping[str, Declaration] = field(default_factory=dict)

    def list_chain(self) -> list[SourceType]:
        """List this type and those it extends, the nearest first."""
        chain: list[SourceType] = []
        current: SourceType | None = self
        while current is not None and current not in chain:
            chain.append(current)
            current = current.parent
        return chain

    def extends_unknown(self) -> bool:
        """Tell whether it extends, at some step, a type no source defines."""
        last = self.list_chain()[-1]
        return last.parent_name is not None and last.parent is None

    def list_family(self) -> list[SourceType]:
        """List this type and those that extend it, at any depth."""
        family: dict[SourceType, None] = {}
        pending: list[SourceType] = [self]
        while pending:
            current = pending.pop()
            if current not in family:
                family[current] = None
                pending.extend(reversed(current.extensions))
        return list(family)

    def list_specific_names(self, name: str) -> list[str]:
        """
        List the specific bindings that ``name`` stands for: itself, or those
        of a generic binding, which adds to an inherited one of its name.
        """
        chain = self.list_chain()
        names = [name] if any(name in each.specifics for each in chain) else []
        for each in chain:
            names += each.generics.get(name, [])
        return list(dict.fromkeys(names))

    def find_bindings(self, name: str) -> Iterator[TypeBinding]:
        """
        Find what an object of exactly this type runs for a specific binding:
        its own or the nearest inherited one (see ``TypeBinding.overrides``).
        """
        nearer: list[TypeBinding] = []
        for each in self.list_chain():
            binding = each.specifics.get(name)
            if binding is None:
                continue
            if not any(other.overrides(binding) for other in nearer):
                yield binding
            nearer.append(binding)


class ObjectType(NamedTuple):
    """The derived type that a declaration gives an object."""

    type: SourceType

    # Whether the object may be of an extension: CLASS, not TYPE.
    polymorphic: bool

    def list_bindings(self, name: str) -> list[TypeBinding]:
        """
        List the bindings with routines that a call of ``name`` may run on the
        object.

        ``type(plane)`` runs its own or an inherited binding.
        ``class(frame)`` also runs each override in a type that extends it.
        The declared type tells what a generic name stands for.
        """
        possible = self.type.list_family() if self.polymorphic else [self.type]
        return list(
            dict.fromkeys(
                binding
                for specific in self.type.list_specific_names(name)
                for each in possible
                for binding in each.find_bindings(specific)
                if not binding.deferred
            )
        )


class _TypeMeaning(NamedTuple):
    """The definitions in the sources that a type name may mean."""

    candidates: tuple[SourceType, ...]

    # Whether it can mean nothing else than the one candidate.
    certain: bool


class SourceTypes:
    """The derived types of the sources, each by its definition."""

    def __init__(self, types: Iterable[SourceType] = ()):
        self._types = {id(each.definition): each for each in types}

        for each in self:
            if each.parent_name is None:
                continue
            meaning = self._find_meaning(each.parent_name, each.lookup)
            if meaning.certain:
                (each.parent,) = meaning.candidates

            # An uncertain parent may still make this type an extension.
            for candidate in meaning.candidates:
                candidate.extensions.append(each)

    def __iter__(self) -> Iterator[SourceType]:
        return iter(self._types.values())

    def _find_meaning(self, name: str, lookup: VisibleNames) -> _TypeMeaning:
        """Find what a type name means to a scope."""
        origins = lookup.find_origins(name, type_name=True)
        if origins is None:
            return _TypeMeaning((), certain=False)

        candidates: list[SourceType] = []
        for found in origins.declared:
            defined = lookup.modules.read_declaring(found).types.get(found.name)
            if defined is not None and id(defined.definition) in self._types:
                candidates.append(self._types[id(defined.definition)])
        return _TypeMeaning(
            tuple(candidates),
            certain=len(candidates) == len(origins.declared) == 1
            and not origins.outside_names
            and not origins.intrinsic_names,
        )

    def read_object_type(
        self, type_spec: str, lookup: VisibleNames
    ) -> ObjectType | None:
        """
        Read a **Type spec** as the scope of ``lookup`` means it.

        Returns None for an intrinsic type, ``class(*)``, and where the sources
        do not show the type.
        """
        written = _DERIVED.fullmatch(normalize(type_spec))
        if written is None:
            return None
        meaning = self._find_meaning(written[2], lookup)
        if not meaning.certain:
            return None
        return ObjectType(meaning.candidates[0], written[1] == "class")

    def select_component(
        self, object_type: ObjectType, name: str
    ) -> ObjectType | None:
        """
        Read the type of a component of an object, or of its parent component:
        ``frame`` in ``self%frame`` is of ``type(frame)``.
        """
        for owner in object_type.type.list_chain():
            if name in owner.components:
                return self.read_object_type(
                    owner.components[name].dtype, owner.lookup
                )
            if name == owner.parent_name and owner.parent is not None:
                return ObjectType(owner.parent, polymorphic=False)
        return None


def read_source_types(lookups: Sequence[VisibleNames]) -> SourceTypes:
    """Read the derived types that the scopes of ``lookups`` define."""
    return SourceTypes(
        _read_source_type(definition, lookup)
        for lookup in lookups
        for definition in walk(
            find_part(lookup.list_scopes()[0], "Specification_Part")
        )
        if kind_of(definition) == "Derived_Type_Def"
    )


def _read_source_type(definition: Base, lookup: VisibleNames) -> SourceType:
    """Read a derived type definition, without the types that it names."""
    found = SourceType(
        definition,
        lookup,
        get_extended_type(require_part(definition, "Derived_Type_Stmt")),
        components=read_declarations(definition),
    )
    bindings = list_children(find_part(definition, "Type_Bound_Procedure_Part"))
    private = any(kind_of(item) == "Binding_Private_Stmt" for item in bindings)
    for item in bindings:
        if kind_of(item) == "Specific_Binding":
            syntax = read_specific_binding(item)
            found.specifics[syntax.name] = TypeBinding(
                found,
                syntax,
                "private" in syntax.attributes
                or (private and "public" not in syntax.attributes),
            )
        elif kind_of(item) == "Generic_Binding":
            generic = read_generic_binding(item)
            found.generics.setdefault(generic.spec.lower(), []).extend(
                generic.bindings
            )
    return found
