"""Find dummy arrays that a residency domain may bind across project sources."""

from collections import defaultdict, deque
from collections.abc import Callable, Iterator, Mapping, Sequence
from typing import NamedTuple

from fparser.two.utils import Base, walk

from compiler.frontend.arguments import list_explicit_dummies, pair_actuals
from compiler.frontend.syntax import (
    HeaderBinding,
    declares_routine_pointers,
    find_header,
    find_part,
    find_statement_of,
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
    list_operands,
    list_reference_parts,
    read_base_name,
    read_binding_label,
    read_specific_binding,
    walk_ancestors,
)
from compiler.resident.associations import Change, Scopes
from compiler.resident.callees import (
    INTRINSIC,
    Call,
    find_declared_interface,
    find_passed_dummy,
    list_calls,
    list_hidden_calls,
    match_calls,
    read_derived_type_name,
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
    DerivedType,
    VisibleNames,
    list_path_parts,
    read_derived_types,
)
from compiler.resident.routines import (
    Routine,
    list_dummy_names,
    list_interface_bodies,
    normalize,
    read_header,
)
from compiler.resident.storage import collect_dummy_targets
from compiler.scopes.resident_splice import ARRAY_BINDINGS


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
    # Element fields use C_LOC even when the binding takes an address.
    if any(
        callee.routine == INTRINSIC + "c_loc"
        for callee in call.callees.routines
    ):
        return True

    if (
        kind_of(node) == "Call_Stmt"
        or call.receiver is None
        or call.binding not in ARRAY_BINDINGS
    ):
        return False

    receiver = read_receiver_type_name(call.receiver, node, scopes)
    return receiver in {None, "resident_domain"} or not call.callees.routines


class _Binding(NamedTuple):
    description: str
    header: Base


class _Conflict(NamedTuple):
    reason: str
    statement: Base


class _Match(NamedTuple):
    left: Base
    right: Base


class _Interface(NamedTuple):
    """A routine interface with its body or None for an implicit one."""

    body: Base | None
    passed: str | None = None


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
        self.implicit: set[_Name] = set()
        self.unseen: set[_Name] = set()
        self.conflicts: dict[_Name, _Conflict] = {}
        self.edges: dict[_Name, set[_Name]] = defaultdict(set)
        self.matches: deque[_Match] = deque()
        self.interfaces: dict[_Name, Base] = {}
        self.parents: dict[_Name, _Name] = {}
        self.components: dict[_Name, dict[str, _Name]] = defaultdict(dict)
        self.constructors: dict[_Name, list[str]] = {}
        self.bindings: dict[_Name, dict[str, _Interface]] = defaultdict(dict)
        self.scopes: list[VisibleNames] = []

    def match(self, left: Base, right: Base) -> None:
        """Both interfaces must agree by position, even with different names."""
        self.matches.append(_Match(left, right))

    def connect_interfaces(self) -> None:
        """Connect matching dummies once all callbacks are known."""
        seen: set[frozenset[int]] = set()
        while self.matches:
            left, right = self.matches.popleft()
            pair = frozenset((id(left), id(right)))
            if pair in seen or left is right:
                continue
            seen.add(pair)
            for left_name, right_name in zip(
                list_dummy_names(left), list_dummy_names(right), strict=False
            ):
                first = _Name(id(left), left_name)
                second = _Name(id(right), right_name)
                if first in self.interfaces and second in self.interfaces:
                    self.match(self.interfaces[first], self.interfaces[second])
                else:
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
                self.implicit.update(
                    _Name(id(scope), name)
                    for name in list_declared_names(statement)
                )

    def index_routine(self, routine: Routine) -> None:
        """Link separate implementations to their declared interfaces."""
        if routine.hosts:
            header = read_header(routine.node)
            name = get_routine_name(header)
            if is_separate_module_procedure(header):
                owner, _ = routine.qualified.rsplit("::", 1)
                interface = self.interfaces.get(
                    _Name(id(self.model.units[owner]), name)
                )
                if interface is not None:
                    self.match(interface, routine.node)
            else:
                self.interfaces[_Name(id(routine.hosts[0]), name)] = (
                    routine.node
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
                    if get_routine_interface(statement) is not None:
                        self.unseen.update(
                            _Name(id(scope), name)
                            for name in list_declared_names(statement)
                        )
                    elif declares_routine_pointers(statement):
                        self.read_initial_targets(lookup, statement, None)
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
        self, lookup: VisibleNames, statement: Base, interface: Base | None
    ) -> None:
        for item in walk(statement):
            if kind_of(item) == "Proc_Decl":
                self.associate(
                    lookup, interface, get_initial_target(item), statement
                )

    def index_type(
        self, lookup: VisibleNames, name: str, derived: DerivedType
    ) -> None:
        """Index components and bindings in the scope that defines a type."""
        scope = lookup.list_scopes()[0]
        key = _Name(id(scope), name)
        if derived.parent:
            parent = self.resolve(lookup, derived.parent, type_name=True)
            if parent:
                self.parents[key] = parent
                self.components[key][derived.parent] = parent
        for component, declaration in derived.components.items():
            typename = read_derived_type_name(declaration.dtype)
            if typename:
                selected = self.resolve(lookup, typename, type_name=True)
                if selected:
                    self.components[key][component] = selected
        fields = self.constructors[key] = []
        for node in walk(derived.definition):
            if kind_of(node) in {
                "Data_Component_Def_Stmt",
                "Proc_Component_Def_Stmt",
            }:
                fields.extend(list_declared_names(node))
            if kind_of(node) == "Proc_Component_Def_Stmt":
                interface = find_declared_interface(node, lookup)
                if (
                    interface is None
                    and get_routine_interface(node) is not None
                ):
                    continue
                passed = None
                if interface is not None:
                    passed = find_passed_dummy(
                        [normalize(attr) for attr in list_attributes(node)],
                        list_dummy_names(interface),
                    )
                for component in list_declared_names(node):
                    self.bindings[key][component] = _Interface(
                        interface, passed
                    )
                self.read_initial_targets(lookup, node, interface)
            elif kind_of(node) == "Specific_Binding":
                binding = read_specific_binding(node)
                body = self.find_interface(lookup, binding.routine)
                if body is not None:
                    passed = find_passed_dummy(
                        binding.attributes, list_dummy_names(body)
                    )
                    self.bindings[key][binding.name] = _Interface(body, passed)

    def match_overrides(self) -> None:
        """Match a binding to the nearest ancestor that declares it."""
        for lookup in self.scopes:
            scope = lookup.list_scopes()[0]
            for name, derived in read_derived_types(scope).items():
                self.index_type(lookup, name, derived)

        for key, bindings in self.bindings.items():
            for name, method in bindings.items():
                ancestor = self.find_binding(self.parents.get(key), name)
                if (
                    ancestor
                    and ancestor.body is not None
                    and method.body is not None
                ):
                    self.match(ancestor.body, method.body)

    def type_chain(self, key: _Name | None) -> Iterator[_Name]:
        """Visit a type and its ancestors, innermost first."""
        seen: set[_Name] = set()
        while key and key not in seen:
            seen.add(key)
            yield key
            key = self.parents.get(key)

    def find_binding(self, key: _Name | None, name: str) -> _Interface | None:
        for owner in self.type_chain(key):
            if method := self.bindings.get(owner, {}).get(name):
                return method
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

    def find_receiver(
        self, scopes: Scopes, parts: Sequence[Base], node: Base
    ) -> _Name | None:
        """Follow the receiver of a binding through nested components."""
        start = scopes.follow_path(
            [read_base_name(part) for part in parts], node
        )
        if start is None or start.named is None:
            return None
        name = read_derived_type_name(start.named.type_spec)
        if name is None:
            return None

        lookup = scopes.names.look_at(node)
        located = start.named.located
        if located and located.module and located.module in self.model.units:
            lookup = lookup.enter(self.model.units[located.module])
        key = self.resolve(lookup, name, type_name=True)
        for part in start.components:
            for owner in self.type_chain(key):
                if selected := self.components.get(owner, {}).get(part):
                    key = selected
                    break
            else:
                return None
        return key

    def find_routine_interface(
        self,
        lookup: VisibleNames,
        value: Base,
        node: Base,
        scopes: Scopes | None,
    ) -> _Interface | None:
        if scopes is None or kind_of(value) not in {
            "Data_Pointer_Object",
            "Data_Ref",
        }:
            key = self.resolve(lookup, str(value).lower())
            if key is not None and (
                key in self.interfaces or key in self.implicit
            ):
                return _Interface(self.interfaces.get(key))
            return None

        parts = list_reference_parts(value)
        # In a pointer assignment the left side groups the receiver as
        # one reference.
        # On the right each part stands alone.
        receiver = (
            list_path_parts(parts[0])
            if kind_of(value) == "Data_Pointer_Object"
            else parts[:-1]
        )
        key = self.find_receiver(scopes, receiver, node)
        return self.find_binding(key, str(parts[-1]).lower())

    def read_constructor(self, scopes: Scopes, node: Base, call: Call) -> None:
        lookup = scopes.names.look_at(node)
        key = self.resolve(
            lookup, str(get_designator(node)).lower(), type_name=True
        )
        if key is None or key not in self.constructors:
            return
        fields = [
            field
            for owner in reversed(list(self.type_chain(key)))
            for field in self.constructors.get(owner, ())
        ]
        for value, name in pair_actuals(fields, call.actuals):
            if name and (method := self.find_binding(key, name)):
                self.associate(lookup, method.body, value, node, scopes)

    def read_assignment(self, scopes: Scopes, node: Base) -> None:
        lookup = scopes.names.look_at(node)
        left = get_assignment_target(node)
        pointer = self.find_routine_interface(lookup, left, node, scopes)
        if pointer is not None:
            self.associate(
                lookup, pointer.body, get_pointer_target(node), node, scopes
            )

    def associate(
        self,
        lookup: VisibleNames,
        pointer: Base | None,
        value: Base,
        node: Base,
        scopes: Scopes | None = None,
    ) -> None:
        """A missing pointer interface here means a known implicit one."""
        target = self.find_routine_interface(lookup, value, node, scopes)
        if target is None:
            return

        if target.body is None:
            if pointer is not None:
                self.forbid(
                    pointer,
                    node,
                    f"{node} would require an explicit interface for {value}",
                )
        elif pointer is None:
            self.forbid(
                target.body,
                node,
                f"{node} requires an explicit interface for the procedure pointer",
            )
        else:
            self.match(pointer, target.body)

    def forward(
        self,
        scopes: Scopes,
        node: Base,
        body: Base,
        arguments: Mapping[str, Base],
    ) -> None:
        for name, value in arguments.items():
            dummy = _Name(id(body), name)
            interface = self.interfaces.get(dummy)
            if interface is not None:
                self.associate(
                    scopes.names.look_at(node), interface, value, node, scopes
                )
            elif actual := _find_dummy(scopes, value, node):
                self.edges[dummy].add(actual)

    def require(self, scopes: Scopes, value: Base, node: Base) -> None:
        dummy = _find_dummy(scopes, get_actual_value(value), node)
        if dummy:
            self.required[dummy] = _Binding(
                f"{scopes.routine.qualified}({dummy.name})",
                read_header(scopes.routine.node),
            )

    def forward_interface(
        self,
        scopes: Scopes,
        node: Base,
        call: Call,
        body: Base,
        passed: str | None = None,
    ) -> None:
        dummies = list_explicit_dummies(list_dummy_names(body), passed)
        arguments = {
            name: value
            for value, name in pair_actuals(dummies, call.actuals)
            if name is not None
        }
        if passed and call.receiver is not None:
            arguments[passed] = call.receiver
        self.forward(scopes, node, body, arguments)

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

        # A known binding and its overrides already agree.
        # Other types can use the same name for unrelated interfaces.
        if method and call.receiver is not None:
            key = self.find_receiver(
                scopes, list_path_parts(call.receiver), node
            )
            binding = self.find_binding(key, method)
            if binding and binding.body is not None:
                self.forward_interface(
                    scopes, node, call, binding.body, binding.passed
                )
                return
        elif not call.callees.routines and kind_of(node) in {
            "Part_Ref",
            "Structure_Constructor",
        }:
            self.read_constructor(scopes, node, call)

        matches = list(match_calls(call, self.model.routines))
        if len(matches) > 1:
            # One specific routine of a generic interface can accept the
            # argument types.
            # Keep all candidates if the types are unknown.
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
                if target.unknown_interface and method is None:
                    lookup = scopes.names.look_at(node)
                    name = str(get_designator(node)).lower()
                    if self.resolve(lookup, name) not in self.unseen:
                        self.forbid(
                            callee.routine.node,
                            node,
                            f"{node} needs an explicit interface for {name}",
                        )
                self.forward(scopes, node, callee.routine.node, arguments)

        if call.callees.reason or call.callees.dummies:
            if (
                not call.implicit_binding
                and method is None
                and kind_of(node) != "Data_Ref"
            ):
                name = str(get_designator(node)).lower()
                interface = self.find_interface(
                    scopes.names.look_at(node), name
                )
                if interface is not None:
                    self.forward_interface(scopes, node, call, interface)
                    if not call.callees.missing:
                        return

            # An opaque call may forward any of its actual arguments.
            for value in call.actuals:
                self.require(scopes, value, node)

    def read_operation(self, scopes: Scopes, node: Base, call: Call) -> None:
        # Even a type-bound operator takes every operand in written order.
        targets = tuple(
            target._replace(passed=None) for target in call.callees.routines
        )
        self.read_call(
            scopes,
            node,
            Call(
                call.callees._replace(routines=targets),
                list_operands(node),
                implicit_binding=True,
            ),
        )

    def read_body(self, scopes: Scopes) -> None:
        execution = find_part(scopes.routine.node, "Execution_Part")
        if execution is None:
            return
        for node in walk(execution):
            if kind_of(node) == "Pointer_Assignment_Stmt":
                self.read_assignment(scopes, node)
            if self.model.routines.operators and kind_of(node).endswith(
                "_Stmt"
            ):
                for call in list_hidden_calls(
                    node,
                    [node],
                    scopes,
                    self.model.routines,
                    operations_only=True,
                ):
                    if call.operation is not None:
                        self.read_operation(scopes, call.operation, call)

        for node in list_explicit_calls(execution, scopes):
            for call in list_calls(node, scopes, self.model.routines):
                if kind_of(node) in DEFINED_OPERATIONS:
                    self.read_operation(scopes, node, call)
                else:
                    self.read_call(scopes, node, call)

    def collect(self, locate: Callable[[Base], str]) -> dict[int, set[str]]:
        self.connect_interfaces()
        pending = deque(self.required)
        required: dict[int, set[str]] = {}
        while pending:
            dummy = pending.popleft()
            if conflict := self.conflicts.get(dummy):
                binding = self.required[dummy]
                raise ValueError(
                    f"Binding {binding.description} at {locate(binding.header)} requires TARGET, "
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
    for lookup in model.lookups:
        targets.index_scope(lookup)

    for scopes in model.scopes.values():
        targets.index_routine(scopes.routine)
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
        line, _ = get_item_span(find_statement_of(statement))
        return source.name_line(line)

    return targets.collect(locate)
