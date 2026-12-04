#
# Copyright 2021-2025 WhiteMech
#
# ------------------------------
#
# This file is part of pddl.
#
# Use of this source code is governed by an MIT-style
# license that can be found in the LICENSE file or at
# https://opensource.org/licenses/MIT.
#
"""
Core module of the package.

It contains the class definitions to build and modify PDDL domains or problems.
"""

from textwrap import indent
from typing import (
    AbstractSet,
    Collection,
    Dict,
    FrozenSet,
    List,
    Mapping,
    Optional,
    Tuple,
    Union,
    cast,
)

from pddl._validation import (
    Functions,
    TypeChecker,
    Types,
    _check_types_in_has_terms_objects,
    validate,
)
from pddl.action import Action
from pddl.custom_types import name as name_type
from pddl.custom_types import namelike, parse_name, to_names, to_types  # noqa: F401
from pddl.durative_action import DurativeAction
from pddl.formatter import (
    print_constants,
    print_functions_with_return_types,
    print_predicates_with_types,
    print_types_or_functions_with_parents,
    remove_empty_lines,
    sort_and_print_collection,
)
from pddl.helpers.base import assert_, check, ensure, ensure_set
from pddl.logic.base import And, Formula, is_literal
from pddl.logic.functions import EqualTo as FunctionEqualTo
from pddl.logic.functions import (
    Metric,
    NumericFunction,
    ObjectAssign,
    ObjectFunction,
)
from pddl.logic.predicates import DerivedPredicate, EqualTo, Predicate
from pddl.logic.temporal import TimedInitialLiteral
from pddl.logic.terms import Constant, Variable
from pddl.parser.symbols import Symbols
from pddl.requirements import Requirements, _extend_domain_requirements


class Domain:
    """A class for a PDDL domain file."""

    def __init__(
        self,
        name: namelike,
        requirements: Optional[Collection["Requirements"]] = None,
        types: Optional[Dict[namelike, Optional[namelike]]] = None,
        constants: Optional[Collection[Constant]] = None,
        predicates: Optional[Collection[Predicate]] = None,  # TODO cannot be empty
        derived_predicates: Optional[
            Collection[DerivedPredicate]
        ] = None,  # TODO cannot be empty
        functions: Optional[
            Mapping[
                Union[NumericFunction, ObjectFunction],
                Optional[Union[name_type, FrozenSet[name_type]]],
            ]
        ] = None,
        actions: Optional[Collection["Action"]] = None,
        durative_actions: Optional[Collection["DurativeAction"]] = None,
    ):
        """
        Initialize a PDDL domain.

        :param name: the name of the domain.
        :param requirements: the requirements supported.
        :param types: the hierarchy of supported types.
            types is a dictionary mapping a type name to its ancestor.
        :param constants: the constants.
        :param predicates: the predicates.
        :param functions: the functions.
            functions is a dictionary mapping a function to its type.
        :param derived_predicates: the derived predicates.
        :param actions: the actions.
        """
        self._name = parse_name(name)
        self._requirements = ensure_set(requirements)
        self._types = Types(types, self._requirements)
        self._constants = ensure_set(constants)
        self._predicates = ensure_set(predicates)
        self._derived_predicates = ensure_set(derived_predicates)
        self._actions = ensure_set(actions)
        self._durative_actions = ensure_set(durative_actions)
        self._functions = Functions(functions, self._requirements, types=self._types)

        self._check_consistency()

    def _check_consistency(self) -> None:
        """Check consistency of a domain instance object."""
        type_checker = TypeChecker(self._types, self.requirements)
        type_checker.check_type(self._constants)
        type_checker.check_type(self._predicates)
        type_checker.check_type(self.functions)
        type_checker.check_type(self._actions)
        type_checker.check_type(self._durative_actions)
        _check_types_in_has_terms_objects(self._actions, self._types.all_types)  # type: ignore
        _check_types_in_has_terms_objects(self._durative_actions, self._types.all_types)  # type: ignore
        self._check_types_in_derived_predicates()

    def _check_types_in_derived_predicates(self) -> None:
        """Check types in derived predicates."""
        dp_list = (
            [dp.predicate for dp in self._derived_predicates]
            if self._derived_predicates
            else set()
        )
        _check_types_in_has_terms_objects(dp_list, self._types.all_types)

    @property
    def name(self) -> name_type:
        """Get the name."""
        return self._name

    @property
    def requirements(self) -> AbstractSet["Requirements"]:
        """Get the PDDL requirements for this domain."""
        return self._requirements

    @property
    def constants(self) -> AbstractSet[Constant]:
        """Get the constants."""
        return self._constants

    @property
    def predicates(self) -> AbstractSet[Predicate]:
        """Get the predicates."""
        return self._predicates

    @property
    def functions(
        self,
    ) -> Dict[
        Union[NumericFunction, ObjectFunction],
        Optional[Union[name_type, FrozenSet[name_type]]],
    ]:
        """Get the functions."""
        return self._functions.raw

    @property
    def derived_predicates(self) -> AbstractSet[DerivedPredicate]:
        """Get the derived predicates."""
        return self._derived_predicates

    @property
    def actions(self) -> AbstractSet["Action"]:
        """Get the actions."""
        return self._actions

    @property
    def durative_actions(self) -> AbstractSet["DurativeAction"]:
        """Get the durative actions."""
        return self._durative_actions

    @property
    def types(self) -> Dict[name_type, Optional[name_type]]:
        """Get the type definitions, if defined. Else, raise error."""
        return self._types.raw

    def __eq__(self, other):
        """Compare with another object."""
        return (
            isinstance(other, Domain)
            and self.name == other.name
            and self.requirements == other.requirements
            and self.types == other.types
            and self.constants == other.constants
            and self.predicates == other.predicates
            and self.functions == other.functions
            and self.derived_predicates == other.derived_predicates
            and self.actions == other.actions
            and self.durative_actions == other.durative_actions
        )

    def __str__(self) -> str:
        """Print a PDDL domain object."""
        result = f"(define (domain {self.name})"
        body = ""
        indentation = " " * 4
        body += sort_and_print_collection("(:requirements ", self.requirements, ")\n")
        body += print_types_or_functions_with_parents("(:types", self.types, ")\n")
        body += print_constants("(:constants", self.constants, ")\n")
        if self.predicates:
            body += f"(:predicates {print_predicates_with_types(self.predicates)})\n"
        if self.functions:
            body += (
                f"(:functions {print_functions_with_return_types(self.functions)})\n"
            )
        body += sort_and_print_collection(
            "",
            self.derived_predicates,
            "",
            to_string=lambda obj: (
                f"({Symbols.DERIVED.value} "
                f"{print_predicates_with_types([obj.predicate])} "
                f"{obj.condition})\n"
            ),
        )
        body += sort_and_print_collection(
            "",
            self.actions,
            "",
            to_string=lambda obj: str(obj) + "\n",
        )
        body += sort_and_print_collection(
            "",
            self.durative_actions,
            "",
            to_string=lambda obj: str(obj) + "\n",
        )
        result = result + "\n" + indent(body, indentation) + "\n)"
        result = remove_empty_lines(result)
        return result


class Problem:
    """A class for a PDDL problem file."""

    def __init__(
        self,
        name: namelike,
        domain: Optional[Domain] = None,
        domain_name: Optional[namelike] = None,
        requirements: Optional[Collection["Requirements"]] = None,
        objects: Optional[Collection["Constant"]] = None,
        init: Optional[Collection[Formula]] = None,
        goal: Optional[Formula] = None,
        metric: Optional[Metric] = None,
    ):
        """
        Initialize the PDDL problem.

        :param name: the name of the PDDL problem.
        :param domain: the PDDL domain.
        :param domain_name: the domain name. Must match with the domain object.
        :param requirements: the set of PDDL requirements.
        :param objects: the set of objects.
        :param init: the initial condition.
        :param goal: the goal condition.
        :param metric: the metric.
        """
        self._name = parse_name(name)
        self._domain: Optional[Domain]
        self._domain_name: name_type
        self._domain, self._domain_name = self._parse_domain_and_domain_name(
            domain, domain_name
        )
        self._requirements: Optional[AbstractSet[Requirements]] = (
            self._parse_requirements(domain, requirements)
        )
        self._objects: AbstractSet[Constant] = ensure_set(objects)
        self._init: AbstractSet[Formula] = ensure_set(init)
        self._goal: Formula = ensure(goal, And())
        self._metric: Optional[Metric] = metric
        validate(
            all(
                is_literal(formula) or isinstance(formula, TimedInitialLiteral)
                for formula in self.init
            ),
            "Not all formulas of initial condition are literals or timed initial literals.",
        )

        self._check_consistency()

    def _parse_domain_and_domain_name(
        self,
        domain: Optional[Domain],
        domain_name: Optional[namelike],
    ) -> Tuple[Optional[Domain], name_type]:
        """
        Parse the domain and domain name.

        If the domain is given, use it. Otherwise, take the domain from the domain name.
        """
        if domain is not None and domain_name is not None:
            check(
                domain.name == domain_name,
                f"got both domain and domain_name, but domain_name differs: {domain.name} != {domain_name}",
                exception_cls=ValueError,
            )
            return domain, parse_name(domain_name)
        if domain is not None:
            return domain, domain.name
        if domain_name is not None:
            return None, parse_name(domain_name)
        raise ValueError("Either domain or domain_name must be given.")

    def _parse_requirements(
        self,
        domain: Optional[Domain],
        requirements: Optional[Collection[Requirements]],
    ) -> Optional[AbstractSet[Requirements]]:
        """
        Parse the requirements.

        If the requirements set is given, use it. Otherwise, take the requirements from the domain.
        """
        if requirements is None:
            return None if domain is None else domain.requirements

        # requirements is not None
        if domain is None:
            return set(cast(Collection[Requirements], requirements))

        check(
            ensure_set(requirements) == domain.requirements,
            f"got both requirements and domain, but requirements differ: {requirements} != {domain.requirements}",
            exception_cls=ValueError,
        )
        return domain.requirements

    def _check_consistency(self) -> None:
        """Check consistency of the PDDL Problem instance object."""
        if self._domain is not None:
            self.check(self._domain)

    def check(self, domain: Domain) -> None:
        """Check the problem definition against a domain definition."""
        validate(
            self.domain_name == domain.name,
            "Domain names don't match.",
        )
        validate(
            self._requirements is None or self._requirements <= domain.requirements,
            "Requirements don't match.",
        )
        types = Types(domain.types, domain.requirements, skip_checks=True)  # type: ignore
        type_checker = TypeChecker(types, domain.requirements)
        type_checker.check_type(self.objects)

        # Init equality (= (f) object) is enabled by :object-fluents alone
        init_type_checker = TypeChecker(
            types, domain.requirements, require_equality=False
        )
        init_type_checker.check_type(self.init)
        type_checker.check_type(self.goal)
        if self.metric is not None:
            type_checker.check_type(self.metric)

        if any(isinstance(f, TimedInitialLiteral) for f in self.init):
            validate(
                Requirements.TIMED_INITIAL_LITERALS in domain.requirements,
                "timed-initial-literals requirement is not specified, but timed initial literals were used.",
            )

        extended_requirements = _extend_domain_requirements(domain.requirements)
        for init_el in self.init:
            if isinstance(init_el, FunctionEqualTo):
                lhs = init_el.operands[0] if init_el.operands else None
                if (
                    isinstance(lhs, NumericFunction)
                    and lhs.name == Symbols.TOTAL_COST.value
                ):
                    validate(
                        Requirements.ACTION_COSTS in domain.requirements,
                        "action costs requirements is not specified, "
                        "but total-cost is initialized.",
                    )
                else:
                    validate(
                        Requirements.NUMERIC_FLUENTS in extended_requirements,
                        "numeric-fluents requirement is not specified, "
                        "but numeric fluents are initialized.",
                    )

            # Object equality may put the ObjectFunction on either side.
            object_equality = isinstance(init_el, EqualTo) and (
                isinstance(init_el.left, ObjectFunction)
                or isinstance(init_el.right, ObjectFunction)
            )

            if object_equality or isinstance(init_el, ObjectAssign):
                validate(
                    Requirements.OBJECT_FLUENTS in extended_requirements,
                    "object-fluents requirement is not specified, "
                    "but object fluents are initialized.",
                )

    @property
    def name(self) -> name_type:
        """Get the name."""
        return self._name

    @property
    def domain(self) -> Domain:
        """Get the domain."""
        assert_(self._domain is not None, "Domain is not set.")
        return cast(Domain, self._domain)

    @domain.setter
    def domain(self, domain: Domain) -> None:
        """Set the domain."""
        self._domain_name = domain.name
        self._domain = domain
        self._check_consistency()

    @property
    def domain_name(self) -> name_type:
        """Get the domain name."""
        if self._domain is not None:
            return self._domain.name

        assert_(self._domain_name is not None, "Domain name is not set.")
        return cast(name_type, self._domain_name)

    @property
    def requirements(self) -> AbstractSet["Requirements"]:
        """Get the requirements."""
        if self._domain is not None:
            return self._domain.requirements

        return self._requirements if self._requirements is not None else set()

    @property
    def objects(self) -> AbstractSet["Constant"]:
        """Get the set of objects."""
        return self._objects

    @property
    def init(self) -> AbstractSet[Formula]:
        """Get the initial state."""
        return self._init

    @property
    def goal(self) -> Formula:
        """Get the goal."""
        return self._goal

    @property
    def metric(self) -> Optional[Metric]:
        """Get the metric."""
        return self._metric

    def __eq__(self, other):
        """Compare with another object."""
        return (
            isinstance(other, Problem)
            and self.name == other.name
            and self._domain == other._domain
            and self.domain_name == other.domain_name
            and self.requirements == other.requirements
            and self.objects == other.objects
            and self.init == other.init
            and self.goal == other.goal
            and self.metric == other.metric
        )

    def __str__(self) -> str:
        """Print a PDDL problem object."""
        result = f"(define (problem {self.name})"
        body = f"(:domain {self.domain_name})\n"
        indentation = " " * 4
        body += sort_and_print_collection("(:requirements ", self.requirements, ")\n")
        if self.objects:
            body += print_constants("(:objects", self.objects, ")\n")
        body += sort_and_print_collection(
            "(:init ", self.init, ")\n", is_mandatory=True
        )
        body += f"{'(:goal ' + str(self.goal) + ')'}\n"
        body += f"{'(:metric ' + str(self.metric) + ')'}\n" if self.metric else ""
        result = result + "\n" + indent(body, indentation) + "\n)"
        result = remove_empty_lines(result)
        return result


class Plan:
    """A class for a PDDL plan."""

    def __init__(self, actions: List[Tuple[namelike, List["Constant"]]]):
        """
        Initialize the PDDL plan.

        :param actions: the actions of the plan.
        """
        self._actions: list[Tuple[namelike, List["Constant"]]] = actions

    @property
    def actions(self) -> List[Tuple[namelike, List["Constant"]]]:
        """Get the actions."""
        return self._actions

    def instantiate(
        self, domain: Domain, problem: Optional[Problem] = None
    ) -> List[Action]:
        """
        Instantiate the actions in the plan.

        Each parameter's type is taken from, in order of preference:
        the type already on the plan's constant; the type declared for that
        object in the problem's objects or the domain's constants; the type
        of the action schema's parameter, if it has exactly one.

        :param domain: the domain holding the action schemas.
        :param problem: optional problem whose objects give the declared types.
        :return: the instantiated actions.
        """
        name_to_schema = {action.name: action for action in domain.actions}
        declared = {c.name: c for c in domain.constants}
        if problem is not None:
            declared.update({o.name: o for o in problem.objects})
        ret = []
        for action_name, parameters in self._actions:
            if action_name not in name_to_schema:
                raise ValueError(f"Action {action_name} not found in domain.")
            action_schema = name_to_schema[action_name]
            if len(parameters) != len(action_schema.parameters):
                raise ValueError(
                    f"Action {action_name} expects {len(action_schema.parameters)} "
                    f"parameters, got {len(parameters)}."
                )
            typed_parameters = [
                self._typed_constant(param, schema_param, declared)
                for param, schema_param in zip(
                    parameters, action_schema.parameters, strict=False
                )
            ]
            ret.append(action_schema.instantiate(typed_parameters))
        return ret

    @staticmethod
    def _typed_constant(
        param: Constant, schema_param: Variable, declared: Dict[name_type, Constant]
    ) -> Constant:
        """Return the plan parameter as a constant carrying its best-known type."""
        if param.type_tags:
            return param
        if param.name in declared and declared[param.name].type_tags:
            return declared[param.name]
        type_tag = (
            next(iter(schema_param.type_tags))
            if len(schema_param.type_tags) == 1
            else None
        )
        return Constant(param.name, type_tag)

    def check(self, domain: Domain, problem: Problem) -> None:
        """Check the plan against a domain and a problem."""
        name_to_schema = {action.name: action for action in domain.actions}
        domain_actions = {action.name for action in domain.actions}
        all_objects = problem.objects | domain.constants
        for action_name, parameters in self._actions:
            action = self._action_to_string(action_name, parameters)
            validate(
                action_name in domain_actions,
                f"Action schema name of {action} not found in domain.",
            )
            validate(
                len(parameters) == len(name_to_schema[action_name].parameters),
                f"Number of parameters of {action} does not match with the action schema in the domain.",
            )
            validate(
                all(param in all_objects for param in parameters),
                f"Some parameters of {action} are not in the problem objects.",
            )

    def _action_to_string(
        self, action_name: namelike, parameters: List["Constant"]
    ) -> str:
        """Convert an action to a string."""
        params = " ".join(str(param) for param in parameters)
        return f"({action_name} {params})"

    def __eq__(self, other):
        """Compare with another object."""
        return isinstance(other, Plan) and self._actions == other._actions

    def __str__(self) -> str:
        """Print a PDDL plan object."""
        actions = []
        for action_name, parameters in self._actions:
            actions.append(self._action_to_string(action_name, parameters))
        return "\n".join(actions)
