"""Find dummy arrays that a residency domain may bind across project sources."""

from collections import defaultdict, deque
from collections.abc import Callable, Mapping, Sequence
from typing import NamedTuple

from fparser.two.utils import Base, walk

from compiler.frontend.syntax import (
    HeaderBinding,
    declares_routine_pointers,
    find_header,
    find_part,
    get_actual_value,
    get_assignment_target,
    get_declared_binding,
    get_designator,
    get_header_binding,
    get_initial_target,
    get_item_span,
    get_keyword,
    get_pointer_target,
    get_routine_interface,
    get_routine_name,
    is_separate_module_procedure,
    kind_of,
    list_attributes,
    list_children,
    list_declared_names,
    list_reference_parts,
    read_base_name,
    read_binding_label,
    read_specific_binding,
    walk_ancestors,
)
from compiler.resident.associations import Change, Scopes
from compiler.resident.callees import (
    Call,
    find_declared_interface,
    list_calls,
    list_scope_lookups,
    match_calls,
    pair_call_arguments,
    read_receiver_type_name,
    takes_arguments,
)
from compiler.resident.change_summaries import (
    CallModel,
    list_explicit_calls,
    read_call_model,
)
from compiler.resident.names import (
    DEFINED_OPERATIONS,
    VisibleNames,
    read_derived_types,
)
from compiler.resident.routines import (
    list_dummy_names,
    list_interface_bodies,
    map_units,
    read_header,
)
from compiler.resident.storage import collect_dummy_targets


class TargetSource(NamedTuple):
    """Expanded source and its original line locations."""

    text: str
    tree: Base
    name_line: Callable[[int], str]


class _Name(NamedTuple):
    """A name in one scope, distinguished even from identical source text."""

    scope: int
    name: str


def _find_dummy(scopes: Scopes, value: Base, at: Base) -> _Name | None:
    """Follow a section or an associate name to its dummy argument."""
    if kind_of(value) not in {"Name", "Part_Ref", "Data_Ref"}:
        return None
    reference = scopes.find_reference(read_base_name(value), at)
    if not isinstance(reference, Change):
        return None

    found = scopes.find_declaration(reference.name, reference.at)
    if found is None or found.node is None:
        return None
    if find_header(found.node) is not None and found.name in list_dummy_names(
        found.node
    ):
        return _Name(id(found.node), found.name)
    return None


def _registers_array(call: Call, node: Base, scopes: Scopes) -> bool:
    """Distinguish runtime functions from user bindings with the same name."""
    if kind_of(node) == "Part_Ref" and read_base_name(node) == "c_loc":
        return not call.callees.routines

    if (
        kind_of(node) == "Call_Stmt"
        or call.receiver is None
        or call.binding
        not in {
            "bind",
            "bind_field",
            "bind_integer32",
            "bind_real32",
            "bind_real64",
            "bind_logical32",
        }
    ):
        return False

    receiver = read_receiver_type_name(call.receiver, node, scopes)
    return receiver in {None, "resident_domain"} or not call.callees.routines


class _Binding(NamedTuple):
    routine: str
    header: Base


class _Conflict(NamedTuple):
    reason: str
    statement: Base


class _Targets:
    """
    Propagate TARGET from each binding to declarations that must agree.

    Edges between corresponding dummy arguments go both ways. A call adds
    a one-way edge from the callee's dummy to the caller's actual argument.
    A caller can pass a bound array to a routine that never binds it.
    """

    def __init__(self, model: CallModel):
        self.model = model
        self.required: dict[_Name, _Binding] = {}
        self.external: set[_Name] = set()
        self.conflicts: dict[_Name, _Conflict] = {}
        self.edges: dict[_Name, set[_Name]] = defaultdict(set)
        self.interfaces: dict[_Name, Base] = {}
        self.parents: dict[_Name, _Name] = {}
        self.bindings: dict[_Name, dict[str, Base]] = defaultdict(dict)
        self.scopes: list[VisibleNames] = []

    def match(self, left: Base, right: Base) -> None:
        """Both interfaces must agree by position, even with different names."""
        for left_name, right_name in zip(
            list_dummy_names(left), list_dummy_names(right), strict=False
        ):
            first = _Name(id(left), left_name)
            second = _Name(id(right), right_name)
            self.edges[first].add(second)
            self.edges[second].add(first)

    def forbid(self, body: Base, node: Base, reason: str) -> None:
        interface = get_routine_name(read_header(body))
        for dummy in collect_dummy_targets(body):
            self.conflicts[_Name(id(body), dummy)] = _Conflict(
                f"{interface}({dummy}) cannot have TARGET because {reason}",
                node,
            )

    def index_scope(self, lookup: VisibleNames) -> None:
        self.scopes.append(lookup)
        scope = lookup.list_scopes()[0]
        for body, header in list_interface_bodies(scope):
            name = get_routine_name(header)
            self.interfaces[_Name(id(scope), name)] = body
            self.index_scope(
                VisibleNames(
                    (body, *lookup.list_scopes()), name, lookup.modules
                )
            )

        dummies = list_dummy_names(scope) if find_header(scope) else ()
        for body, header in list_interface_bodies(scope, abstract=False):
            name = get_routine_name(header)
            if name in dummies or is_separate_module_procedure(header):
                continue
            self.match_external(name, body, header, get_header_binding(header))

        for statement in list_children(find_part(scope, "Specification_Part")):
            kind = kind_of(statement)
            if (
                kind == "External_Stmt"
                or (
                    kind == "Type_Declaration_Stmt"
                    and "external"
                    in {attr.lower() for attr in list_attributes(statement)}
                )
                or (
                    kind == "Procedure_Declaration_Stmt"
                    and get_routine_interface(statement) is None
                )
            ):
                self.external.update(
                    _Name(id(scope), name)
                    for name in list_declared_names(statement)
                )

    def match_external(
        self,
        name: str,
        body: Base,
        declaration: Base,
        binding: HeaderBinding | None,
    ) -> None:
        """Match definitions by external name or C label."""
        if binding is None:
            implementations = (f"$external::{name}",)
        else:
            label = read_binding_label(binding, name)
            implementations = self.model.routines.labels.get(label or "", ())
            if not implementations:
                self.forbid(
                    body,
                    declaration,
                    "its external BIND(C) interface must stay unchanged",
                )
        for implementation in implementations:
            if scopes := self.model.scopes.get(implementation):
                self.match(body, scopes.routine.node)

    def read_declarations(self) -> None:
        for lookup in self.scopes:
            scope = lookup.list_scopes()[0]
            for statement in list_children(
                find_part(scope, "Specification_Part")
            ):
                if kind_of(statement) != "Procedure_Declaration_Stmt":
                    continue
                interface = find_declared_interface(statement, lookup)
                if interface is None:
                    continue
                pointer = declares_routine_pointers(statement)
                dummies = list_dummy_names(scope) if find_header(scope) else ()
                for name in list_declared_names(statement):
                    self.interfaces[_Name(id(scope), name)] = interface
                    if not pointer and name not in dummies:
                        self.match_external(
                            name,
                            interface,
                            statement,
                            get_declared_binding(statement),
                        )
                if pointer:
                    self.read_initial_targets(lookup, statement, interface)

    def read_initial_targets(
        self, lookup: VisibleNames, statement: Base, interface: Base
    ) -> None:
        for item in walk(statement):
            if kind_of(item) == "Proc_Decl":
                self.associate(
                    lookup, interface, get_initial_target(item), statement
                )

    def match_overrides(self) -> None:
        """Match a binding to the nearest ancestor that declares it."""
        for lookup in self.scopes:
            scope = lookup.list_scopes()[0]
            for name, derived in read_derived_types(scope).items():
                key = _Name(id(scope), name)
                if derived.parent:
                    parent = self.resolve(
                        lookup, derived.parent, type_name=True
                    )
                    if parent:
                        self.parents[key] = parent
                for node in walk(derived.definition):
                    if kind_of(node) == "Proc_Component_Def_Stmt":
                        interface = find_declared_interface(node, lookup)
                        if interface is not None:
                            for component in list_declared_names(node):
                                self.bindings[key][component] = interface
                            self.read_initial_targets(lookup, node, interface)
                    elif kind_of(node) == "Specific_Binding":
                        binding = read_specific_binding(node)
                        body = self.find_interface(lookup, binding.routine)
                        if body is not None:
                            self.bindings[key][binding.name] = body

        for key, bindings in self.bindings.items():
            for name, body in bindings.items():
                ancestor = self.find_binding(self.parents.get(key), name)
                if ancestor is not None:
                    self.match(ancestor, body)

    def find_binding(self, key: _Name | None, name: str) -> Base | None:
        seen: set[_Name] = set()
        while key and key not in seen:
            seen.add(key)
            body = self.bindings.get(key, {}).get(name)
            if body is not None:
                return body
            key = self.parents.get(key)
        return None

    def resolve(
        self, lookup: VisibleNames, name: str, *, type_name: bool = False
    ) -> _Name | None:
        resolver = self.model.modules.resolver
        found = resolver.find_declared(
            lookup.list_scopes(), name, type_name=type_name
        )
        if found is None:
            return None
        owner = resolver.find_declaring_node(found)
        return _Name(id(owner), found.name)

    def find_interface(self, lookup: VisibleNames, name: str) -> Base | None:
        key = self.resolve(lookup, name)
        return self.interfaces.get(key) if key else None

    def find_component(
        self, scopes: Scopes, value: Base, node: Base
    ) -> Base | None:
        parts = list_reference_parts(value)
        name = read_receiver_type_name(parts[0], node, scopes)
        if name is None:
            return None
        key = self.resolve(scopes.names.look_at(node), name, type_name=True)
        return self.find_binding(key, str(parts[-1]).lower())

    def read_assignment(self, scopes: Scopes, node: Base) -> None:
        lookup = scopes.names.look_at(node)
        left = get_assignment_target(node)
        if kind_of(left) == "Data_Pointer_Object":
            pointer = self.find_component(scopes, left, node)
        else:
            pointer = self.find_interface(lookup, str(left).lower())
        if pointer is not None:
            self.associate(
                lookup, pointer, get_pointer_target(node), node, scopes
            )

    def associate(
        self,
        lookup: VisibleNames,
        pointer: Base,
        value: Base,
        node: Base,
        scopes: Scopes | None = None,
    ) -> None:
        if scopes and kind_of(value) == "Data_Ref":
            component = self.find_component(scopes, value, node)
            if component is not None:
                self.match(pointer, component)
            return

        name = str(value).lower()
        target = self.resolve(lookup, name)
        if target is not None and target in self.interfaces:
            self.match(pointer, self.interfaces[target])
        elif target in self.external:
            self.forbid(
                pointer,
                node,
                f"{node} would require an explicit interface for {name}",
            )

    def forward(
        self,
        scopes: Scopes,
        node: Base,
        body: Base,
        arguments: Mapping[str, Base],
    ) -> None:
        for name, value in arguments.items():
            slot = _Name(id(body), name)
            interface = self.interfaces.get(slot)
            if interface is not None:
                self.associate(
                    scopes.names.look_at(node), interface, value, node, scopes
                )
            elif actual := _find_dummy(scopes, value, node):
                self.edges[slot].add(actual)

    def require(self, scopes: Scopes, value: Base, node: Base) -> None:
        dummy = _find_dummy(scopes, get_actual_value(value), node)
        if dummy:
            self.required[dummy] = _Binding(
                f"{scopes.routine.qualified}({dummy.name})",
                read_header(scopes.routine.node),
            )

    def read_call(self, scopes: Scopes, node: Base, call: Call) -> None:
        if not call.actuals:
            return

        method = call.binding
        if _registers_array(call, node, scopes):
            values = next(
                (
                    arg
                    for arg in call.actuals
                    if (get_keyword(arg) or "").lower() == "values"
                ),
                call.actuals[0],
            )
            self.require(scopes, values, node)
            return

        matches = list(match_calls(call, self.model.routines))
        if call.receiver is None and len(matches) > 1:
            # One specific routine of a generic interface can accept the
            # argument types. Keep all candidates if the types are unknown.
            matches = [
                match
                for match in matches
                if takes_arguments(
                    match.callee.routine,
                    match.arguments,
                    node,
                    scopes,
                    self.model.routines,
                )
            ] or matches
        for target, arguments in matches:
            callee = self.model.scopes.get(target.routine)
            if callee:
                if target.routine.startswith("$external::") and method is None:
                    lookup = scopes.names.look_at(node)
                    name = str(get_designator(node)).lower()
                    if (
                        self.resolve(lookup, name) in self.external
                        or lookup.find_meaning(name) is None
                    ):
                        self.forbid(
                            callee.routine.node,
                            node,
                            f"{node} needs an explicit interface for {name}",
                        )
                self.forward(scopes, node, callee.routine.node, arguments)

        if call.callees.reason or call.callees.dummies:
            if method is None and kind_of(node) != "Data_Ref":
                name = str(get_designator(node)).lower()
                interface = self.find_interface(
                    scopes.names.look_at(node), name
                )
                if interface is not None:
                    arguments = {
                        name: value
                        for value, name in pair_call_arguments(
                            list_dummy_names(interface), call.actuals, None
                        )
                        if name is not None
                    }
                    self.forward(scopes, node, interface, arguments)
                    if not call.callees.missing:
                        return

            # An opaque call may forward any of its actual arguments.
            for value in call.actuals:
                self.require(scopes, value, node)

    def read_body(self, scopes: Scopes) -> None:
        execution = find_part(scopes.routine.node, "Execution_Part")
        if execution is None:
            return
        for node in walk(execution):
            if kind_of(node) == "Pointer_Assignment_Stmt":
                self.read_assignment(scopes, node)
        for node in list_explicit_calls(execution, scopes):
            if kind_of(node) in DEFINED_OPERATIONS:
                continue
            for call in list_calls(node, scopes, self.model.routines):
                self.read_call(scopes, node, call)

    def collect(self, locate: Callable[[Base], str]) -> dict[int, set[str]]:
        pending = deque(self.required)
        required: dict[int, set[str]] = {}
        while pending:
            dummy = pending.popleft()
            if conflict := self.conflicts.get(dummy):
                binding = self.required[dummy]
                raise ValueError(
                    f"Binding {binding.routine} at {locate(binding.header)} requires TARGET, "
                    f"but {conflict.reason} at {locate(conflict.statement)}"
                )
            required.setdefault(dummy.scope, set()).add(dummy.name)
            for other in self.edges.get(dummy, ()):
                if other not in self.required:
                    self.required[other] = self.required[dummy]
                    pending.append(other)
        return required


def find_required_targets(
    sources: Sequence[TargetSource],
    outside_code: Sequence[str],
) -> dict[int, set[str]]:
    """
    Find required dummy arguments by scope identity in the expanded sources.

    Keep the trees alive through writing. Equal nodes in different scopes
    can describe different dummy arguments.
    """
    trees = [source.tree for source in sources]
    model = read_call_model(
        [source.text for source in sources], trees, outside_code
    )
    targets = _Targets(model)
    units = map_units(trees)
    for lookup in list_scope_lookups(
        units, model.scopes.values(), model.modules
    ):
        targets.index_scope(lookup)

    for scopes in model.scopes.values():
        routine = scopes.routine
        if routine.hosts:
            header = read_header(routine.node)
            name = get_routine_name(header)
            if is_separate_module_procedure(header):
                owner, _ = routine.qualified.rsplit("::", 1)
                interface = targets.interfaces.get(
                    _Name(id(units[owner]), name)
                )
                if interface is not None:
                    targets.match(interface, routine.node)
            else:
                targets.interfaces[_Name(id(routine.hosts[0]), name)] = (
                    routine.node
                )
    targets.read_declarations()
    targets.match_overrides()
    for scopes in model.scopes.values():
        targets.read_body(scopes)

    def locate(statement: Base) -> str:
        root = next(
            node
            for node in walk_ancestors(statement)
            if kind_of(node) == "Program"
        )
        source = next(source for source in sources if source.tree is root)
        if not kind_of(statement).endswith("_Stmt"):
            statement = next(
                node
                for node in walk_ancestors(statement)
                if kind_of(node).endswith("_Stmt")
            )
        line, _ = get_item_span(statement)
        return source.name_line(line)

    return targets.collect(locate)
