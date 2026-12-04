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

"""Implementation of the PDDL domain parser."""

from typing import (
    AbstractSet,
    Any,
    Dict,
    FrozenSet,
    List,
    Mapping,
    Optional,
    Sequence,
    Set,
    Tuple,
    Union,
)

from lark import ParseError, Token, Transformer

from pddl.action import Action
from pddl.core import Domain
from pddl.custom_types import name
from pddl.durative_action import DurativeAction
from pddl.exceptions import PDDLMissingRequirementError, PDDLParsingError
from pddl.helpers.base import assert_
from pddl.logic.base import And, ExistsCondition, ForallCondition, Imply, Not, OneOf, Or
from pddl.logic.effects import Forall, When
from pddl.logic.functions import (
    Divide,
    FunctionExpression,
    GreaterEqualThan,
    GreaterThan,
    LesserEqualThan,
    LesserThan,
    Minus,
    NumericFunction,
    NumericValue,
    ObjectFunction,
    Plus,
    Times,
    UnaryMinus,
)
from pddl.logic.predicates import DerivedPredicate, Predicate
from pddl.logic.temporal import (
    Duration,
    SimpleDurationConstraint,
    TimedCondition,
    TimedEffect,
    TimeSpecifier,
)
from pddl.logic.terms import Constant, Variable
from pddl.parser._update_type_tags import update_type_tags
from pddl.parser.base import BaseParser
from pddl.parser.resolver import Resolver
from pddl.parser.symbols import BINARY_COMP_SYMBOLS, Symbols, TemporalSymbols
from pddl.parser.typed_list_parser import TypedListParser
from pddl.requirements import Requirements, _extend_domain_requirements


class DomainTransformer(Transformer[Any, Domain]):
    """Domain Transformer."""

    def __init__(self, *args, enforce_requirements: bool = True, **kwargs) -> None:
        """Initialize the domain transformer."""
        super().__init__(*args, **kwargs)

        self._constants_by_name: Dict[str, Constant] = {}
        self._predicates_by_name: Dict[str, Predicate] = {}
        self._functions_by_name: Dict[str, Union[NumericFunction, ObjectFunction]] = {}
        self._current_parameters_by_name: Dict[str, Variable] = {}
        self._requirements: Set[Requirements] = set()
        self._extended_requirements: Set[Requirements] = set()
        self._types: Optional[Mapping[name, Optional[name]]] = None
        self._enforce_requirements = enforce_requirements
        self._resolver = Resolver(self)

    @property
    def types_hierarchy(self) -> Mapping[name, Optional[name]]:
        """Return the read-only types hierarchy."""
        if self._types is None:
            raise RuntimeError("Types hierarchy is not available yet.")
        return self._types

    def start(self, args):
        """Entry point."""
        return args[0]

    def domain(self, args):
        """Process the 'domain' rule."""
        args = [arg for arg in args if arg is not None]
        kwargs = {}
        actions = []
        durative_actions = []
        derived_predicates = []
        for arg in args[2:-1]:
            if isinstance(arg, Action):
                actions.append(arg)
            elif isinstance(arg, DurativeAction):
                durative_actions.append(arg)
            elif isinstance(arg, DerivedPredicate):
                derived_predicates.append(arg)
            else:
                assert_(isinstance(arg, dict))
                kwargs.update(arg)
        kwargs.update(
            actions=actions,
            durative_actions=durative_actions,
            derived_predicates=derived_predicates,
        )
        self._types = None
        return Domain(**kwargs)

    def domain_def(self, args):
        """Process the 'domain_def' rule."""
        return dict(name=args[2])

    def set_requirements(self, requirements: AbstractSet[Requirements]) -> None:
        """Set the active requirements and their implied requirements."""
        self._requirements = set(requirements)
        self._extended_requirements = _extend_domain_requirements(self._requirements)

    def set_functions(self, functions_by_name) -> None:
        """Replace the function signature table (Gamma) for problem parsing."""
        self._functions_by_name = functions_by_name

    def set_constants(self, constants_by_name) -> None:
        """Replace the term-resolution table (domain constants + problem objects)."""
        self._constants_by_name = dict(constants_by_name)

    def requirements(self, args):
        """Process the 'requirements' rule."""
        self.set_requirements({Requirements(r[1:]) for r in args[2:-1]})

        return dict(requirements=self._requirements)

    def types(self, args):
        """Parse the 'types' rule."""
        has_typing_requirement = self._has_requirement(Requirements.TYPING)
        types_definition = args[2]
        have_type_hierarchy = any(types_definition.values())
        if have_type_hierarchy and not has_typing_requirement:
            raise PDDLMissingRequirementError(Requirements.TYPING)
        for k in types_definition:
            if types_definition[k] == Symbols.OBJECT.value:
                types_definition[k] = None

        # record types hierarchy for later use during the parsing
        # safety check: make sure self._types is not set
        assert_(self._types is None, "parser is in an unexpected state")
        self._types = types_definition

        return dict(types=types_definition)

    def constants(self, args):
        """Process the 'constant_def' rule."""
        self._constants_by_name = {
            name: Constant(name, type_tags) for name, type_tags in args[2].items()
        }
        return dict(constants=list(self._constants_by_name.values()))

    def predicates(self, args):
        """Process the 'predicates' rule."""
        predicates = args[2:-1]
        self._predicates_by_name = {p.name: p for p in predicates}
        return dict(predicates=predicates)

    def functions(self, args):
        """Process the 'functions' rule."""
        function_definition = args[2]
        functions = {}

        for skeleton, return_type in function_definition.items():
            if return_type is None or str(return_type).lower() == "number":
                function = NumericFunction(skeleton.name, *skeleton.terms)
            else:
                if not self._has_requirement(Requirements.OBJECT_FLUENTS):
                    raise PDDLMissingRequirementError(Requirements.OBJECT_FLUENTS)
                if not self._has_requirement(Requirements.TYPING):
                    raise PDDLMissingRequirementError(Requirements.TYPING)

                type_tags = (
                    return_type if isinstance(return_type, frozenset) else {return_type}
                )
                function = ObjectFunction(
                    skeleton.name,
                    *skeleton.terms,
                    type_tags=type_tags,
                )

            functions[function] = return_type

        self._functions_by_name = {f.name: f for f in functions}
        return dict(functions=functions)

    def action_def(self, args):
        """Process the 'action_def' rule."""
        action_name = args[2]
        variables = args[4]

        # process action body; ":precondition" and ":effect" are both optional,
        # and a missing one shows up as a pair of None placeholders
        _children = args[5].children
        action_body = {
            _children[i][1:]: _children[i + 1]
            for i in range(0, len(_children), 2)
            if _children[i] is not None
        }
        return Action(action_name, variables, **action_body)

    def derived_predicates(self, args):
        """Process the 'derived_predicates' rule."""
        dp_predicate = args[2]
        dp_condition = args[3]

        # we need to make sure the variables in the condition of the derived predicate
        # have type tags compatible with the variables in the corresponding predicate definition
        # to do so, we read the type tags of the predicate arguments from the predicate definition in (:predicates ...)
        if dp_predicate.name not in self._predicates_by_name:
            raise ParseError(f"Predicate '{dp_predicate.name}' not defined.")
        predicate_def = self._predicates_by_name[dp_predicate.name]
        if len(predicate_def.terms) != len(dp_predicate.terms):
            raise ParseError(
                f"Derived predicate '{dp_predicate.name}' has {len(dp_predicate.terms)} arguments, "
                f"but predicate definition has {len(predicate_def.terms)} arguments."
            )

        # this is the mapping we will use to update the type tags of the variables occurrences
        # in the condition of the derived predicate
        current_var_to_types: Dict[str, FrozenSet[str]] = {}
        for idx, term in enumerate(dp_predicate.terms):
            assert_(
                isinstance(term, Variable),
                f"Expected Variable, got {type(term).__name__}",
            )

            # if the term has no type tags, we try to use the type tags from the predicate definition
            if len(term.type_tags) == 0:
                # if the predicate definition specifies type tags for this argument, we use it.
                # this has the effect of updating the type tags of the variable occurrence in both the dp_predicate
                # and the dp_condition.
                if len(predicate_def.terms[idx].type_tags) != 0:
                    current_var_to_types[term.name] = frozenset(
                        predicate_def.terms[idx].type_tags
                    )
            else:
                # otherwise, we use the type tags from the definition of the derived predicate
                current_var_to_types[term.name] = frozenset(term.type_tags)

                # however, in this case, we also need to make sure that the type tags in the condition of the
                # derived predicate are consistent with the type tags in the predicate definition
                try:
                    self._check_subtypes(
                        term.type_tags, predicate_def.terms[idx].type_tags
                    )
                except PDDLParsingError as e:
                    raise PDDLParsingError(
                        f"Type tags in condition and predicate definition do not match "
                        f"for variable '{term.name}' (position {idx}) in predicate '{dp_predicate.name}': {e}"
                    ) from e

        new_predicate = update_type_tags(dp_predicate, current_var_to_types)
        new_condition = update_type_tags(dp_condition, current_var_to_types)
        return DerivedPredicate(new_predicate, new_condition)

    def durative_action_def(self, args):
        """Process the 'durative_action_def' rule."""
        if not self._has_requirement(Requirements.DURATIVE_ACTIONS):
            raise PDDLMissingRequirementError(Requirements.DURATIVE_ACTIONS)
        action_name = args[2]
        variables = args[4]
        duration = args[6]
        condition = args[8]
        effect = args[10]
        return DurativeAction(action_name, variables, duration, condition, effect)

    def duration_constraint(self, args):
        """Process the 'duration_constraint' rule."""
        if len(args) == 1:
            return Duration(args[0])
        if len(args) == 2:
            return Duration()
        # '(and c1 c2 ...)' groups several simple duration constraints
        if args[1] == Symbols.AND.value:
            return Duration(*args[2:-1])
        raise PDDLParsingError("Invalid duration constraint.")  # pragma: no cover

    def time_specifier(self, args):
        """Process the 'time_specifier' rule."""
        return TimeSpecifier(str(args[0]))

    def simple_duration_constraint(self, args):
        """Process the 'simple_duration_constraint' rule."""
        # Handle the '(at start/end <constraint>)' form.
        if args[1] == TemporalSymbols.AT.value:
            inner = args[3]
            # BNF permits recursion, but nested time specifiers are not
            # representable by SimpleDurationConstraint; reject semantically.
            if inner.time_specifier is not None:
                raise PDDLParsingError(
                    "Nested duration time specifiers are not allowed."
                )
            return SimpleDurationConstraint(
                inner.operator,
                inner.expression,
                time_specifier=args[2],
            )
        # Otherwise this is a bare '<op> ?duration <expr>' constraint.
        operator = args[1]
        # Strict inequalities are only allowed with :duration-inequalities
        if operator in {
            Symbols.LESSER_EQUAL.value,
            Symbols.GREATER_EQUAL.value,
        } and not self._has_requirement(Requirements.DURATION_INEQUALITIES):
            raise PDDLMissingRequirementError(Requirements.DURATION_INEQUALITIES)
        return SimpleDurationConstraint(operator, args[3])

    def da_gd(self, args):
        """Process the 'da_gd' rule."""
        # Single nested durative goal descriptor.
        if len(args) == 1:
            return args[0]
        # Empty '()' condition is always true.
        if len(args) == 2:
            return And()
        # '(and g1 ...)' conjoins several durative goal descriptors.
        if args[1] == Symbols.AND.value:
            return And(*args[2:-1])
        # '(forall (...) g)' requires universal/quantified precondition support.
        if args[1] == Symbols.FORALL.value:
            if not bool(
                {
                    Requirements.UNIVERSAL_PRECONDITION,
                    Requirements.QUANTIFIED_PRECONDITION,
                    Requirements.ADL,
                }
                & self._extended_requirements
            ):
                raise PDDLMissingRequirementError(Requirements.UNIVERSAL_PRECONDITION)
            variables = [Variable(var_name, tags) for var_name, tags in args[3]]
            return ForallCondition(cond=args[5], variables=variables)
        raise PDDLParsingError("Invalid durative condition.")  # pragma: no cover

    def timed_gd(self, args):
        """Process the 'timed_gd' rule."""
        if args[1] == TemporalSymbols.AT.value:
            return TimedCondition(args[2], args[3])
        return TimedCondition(TimeSpecifier.OVER_ALL, args[3])

    def da_effect(self, args):
        """Process the 'da_effect' rule."""
        if len(args) == 1:
            return args[0]
        if len(args) == 2:
            return And()
        # '(and e1 ...)' conjoins several durative effects.
        if args[1] == Symbols.AND.value:
            return And(*args[2:-1])
        # '(forall (...) e)' applies the effect to every matching object.
        if args[1] == Symbols.FORALL.value:
            variables = [Variable(var_name, tags) for var_name, tags in args[3]]
            return Forall(effect=args[5], variables=variables)
        # '(when condition effect)' is a conditional durative effect.
        if args[1] == Symbols.WHEN.value:
            return When(args[2], args[3])
        raise PDDLParsingError("Invalid durative effect.")  # pragma: no cover

    def timed_effect(self, args):
        """Process the 'timed_effect' rule."""
        return TimedEffect(args[2], args[3])

    def da_cond_effect(self, args):
        """Process the 'da_cond_effect' rule."""
        return self.cond_effect(args)

    def da_p_effect(self, args):
        """Process the 'da_p_effect' rule."""
        return self.p_effect(args)

    def action_parameters(self, args):
        """Process the 'action_parameters' rule."""
        self._current_parameters_by_name = {
            var_name: Variable(var_name, tags) for var_name, tags in args[1]
        }
        return list(self._current_parameters_by_name.values())

    def emptyor_pregd(self, args):
        """Process the 'emptyor_pregd' rule."""
        if len(args) == 2:
            return Or()
        else:
            assert_(len(args) == 1)
            return args[0]

    def gd_not(self, args):
        """Process the 'gd' not rule."""
        if not bool(
            {Requirements.NEG_PRECONDITION, Requirements.ADL}
            & self._extended_requirements
        ):
            # raise PDDLMissingRequirementError(Requirements.NEG_PRECONDITION)
            # TODO temporary change; remove
            pass
        return Not(args[2])

    def gd_and(self, args):
        """Process the 'gd_and' rule."""
        operands = args[2:-1]
        return And(*operands)

    def gd_or(self, args):
        """Process the 'gd' or rule."""
        if not (
            self._has_requirement(Requirements.DIS_PRECONDITION)
            or self._has_requirement(Requirements.ADL)
        ):
            raise PDDLMissingRequirementError(Requirements.DIS_PRECONDITION)
        operands = args[2:-1]
        return Or(*operands)

    def gd_imply(self, args):
        """Process the 'gd' imply rule."""
        if not (
            self._has_requirement(Requirements.DIS_PRECONDITION)
            or self._has_requirement(Requirements.ADL)
        ):
            raise PDDLMissingRequirementError(Requirements.DIS_PRECONDITION)
        return Imply(args[2], args[3])

    def gd_quantifiers(self, args):
        """Process the 'gd' quantifiers rule."""
        req, cond_class = {
            Symbols.FORALL.value: (
                Requirements.UNIVERSAL_PRECONDITION,
                ForallCondition,
            ),
            Symbols.EXISTS.value: (
                Requirements.EXISTENTIAL_PRECONDITION,
                ExistsCondition,
            ),
        }[args[1]]
        if not any(
            self._has_requirement(requirement)
            for requirement in {
                req,
                Requirements.QUANTIFIED_PRECONDITION,
                Requirements.ADL,
            }
        ):
            raise PDDLMissingRequirementError(req)
        variables = [Variable(var_name, tags) for var_name, tags in args[3]]
        condition = args[5]
        return cond_class(cond=condition, variables=variables)

    def gd_comparison(self, args):
        """Process the 'gd' comparison rule."""
        if not self._has_requirement(Requirements.NUMERIC_FLUENTS):
            raise PDDLMissingRequirementError(Requirements.NUMERIC_FLUENTS)
        left = args[2]
        right = args[3]
        if args[1] == Symbols.GREATER_EQUAL.value:
            return GreaterEqualThan(left, right)
        elif args[1] == Symbols.GREATER.value:
            return GreaterThan(left, right)
        elif args[1] == Symbols.LESSER_EQUAL.value:
            return LesserEqualThan(left, right)
        elif args[1] == Symbols.LESSER.value:
            return LesserThan(left, right)
        else:
            raise PDDLParsingError(f"Unknown comparison operator: {args[1]}")

    def gd(self, args):
        """Process the 'gd' rule."""
        if len(args) == 1:
            return args[0]
        elif args[1] == Symbols.NOT.value:
            return self.gd_not(args)
        elif args[1] == Symbols.AND.value:
            return self.gd_and(args)
        elif args[1] == Symbols.OR.value:
            return self.gd_or(args)
        elif args[1] == Symbols.IMPLY.value:
            return self.gd_imply(args)
        elif args[1] in [Symbols.FORALL.value, Symbols.EXISTS.value]:
            return self.gd_quantifiers(args)
        elif args[1] in BINARY_COMP_SYMBOLS:
            return self.gd_comparison(args)

    def num_literal(self, args):
        """Process the 'num_literal' rule."""
        n = args[0]
        return float(n) if "." in n else int(n)

    def emptyor_effect(self, args):
        """Process the 'emptyor_effect' rule."""
        if len(args) == 2:
            return Or()
        else:
            return args[0]

    def effect(self, args):
        """Process the 'effect' rule."""
        if len(args) == 1:
            return args[0]
        if args[1] == Symbols.AND.value:
            return And(*args[2:-1])
        raise ValueError("case not recognized")

    def c_effect(self, args):
        """Process the 'c_effect' rule."""
        if len(args) == 1:
            return args[0]
        if args[1] == Symbols.FORALL.value:
            variables = [Variable(var_name, tags) for var_name, tags in args[3]]
            return Forall(effect=args[-2], variables=variables)
        if args[1] == Symbols.WHEN.value:
            return When(args[2], args[3])
        if args[1] == Symbols.ONEOF.value:
            if not self._has_requirement(Requirements.NON_DETERMINISTIC):
                raise PDDLMissingRequirementError(Requirements.NON_DETERMINISTIC)
            return OneOf(*args[2:-1])
        raise ValueError()

    def p_effect(self, args):
        """Process the 'p_effect' rule."""
        if len(args) == 1:
            return args[0]
        else:
            return Not(args[2])

    def cond_effect(self, args):
        """Process the 'cond_effect' rule."""
        if len(args) >= 3 and args[1] == Symbols.AND.value:
            p_effects = args[2:-1]
            return And(*p_effects)
        assert_(len(args) == 1)
        return args[0]

    def value(self, args):
        """Build a generic value used by equality and assignment.

        Unlike f_exp, this rule also admits object terms. The resolver
        decides whether the resulting value is numeric or object.
        """
        if len(args) == 1:
            value = args[0]
            if isinstance(value, Token) and value.type == "NUMBER":
                return NumericValue(float(value) if "." in value else int(value))
            return value

        op = None
        if args[1] == Symbols.MINUS.value:
            op = UnaryMinus if len(args[2:-1]) == 1 else Minus
        elif args[1] == Symbols.PLUS.value:
            op = Plus
        elif args[1] == Symbols.TIMES.value:
            op = Times
        elif args[1] == Symbols.DIVIDE.value:
            op = Divide
        if op is None:
            raise PDDLParsingError(f"Unrecognized operator: {args[1]}")
        return op(*(self._resolver.resolve_numeric_operand(x) for x in args[2:-1]))

    def assignment_target(self, args):
        """Return the bare NAME token or the resolved function application."""
        return args[0]

    # `da_assignment` is deliberately a separate grammar rule: its name is how
    # the transformer knows ?duration is allowed in the value expressions.
    def assignment_value(self, args):
        """Return the already-transformed value or UNDEFINED token."""
        return args[0]

    def assignment(self, args):
        """Resolve a non-durative assignment effect."""
        return self._resolver.resolve_assignment(args[1], args[2], args[3])

    def da_assignment(self, args):
        """Resolve a durative assignment effect (allows ?duration)."""
        return self._resolver.resolve_assignment(
            args[1], args[2], args[3], durative=True
        )

    def _constant_or_variable(self, t):
        """Get the constant, variable, or function term with the given name."""
        if isinstance(t, (Constant, ObjectFunction)):
            return t
        # Normalize raw token/string to a 'name' so lookup is case-insensitive
        # and hashes consistently with the dictionary keys.
        key = name(t) if isinstance(t, str) else t
        # Case where the term is a free variable (bug) or comes from a parent quantifier
        if key not in self._current_parameters_by_name:
            return Variable(str(t), {})
        return self._current_parameters_by_name[key]

    def _term(self, t):
        """Resolve a value that must be a PDDL term."""
        if isinstance(t, (Constant, Variable, ObjectFunction)):
            return t
        if isinstance(t, NumericFunction):
            raise PDDLParsingError("Numeric function cannot be used as a term.")
        return self._constant_or_variable(t)

    def atomic_formula_term(self, args):
        """Process the 'atomic_formula_term' rule."""
        # Equality is no longer handled here; it lives in equality().
        # This keeps the rule unambiguous for both LALR and the transformer.
        predicate_name = args[1]
        terms = [self._term(t) for t in args[2:-1]]
        return Predicate(predicate_name, *terms)

    def equality(self, args):
        """Resolve '=' as object equality or numeric equality."""
        return self._resolver.resolve_equality(args[2], args[3])

    def constant(self, args):
        """Process the 'constant' rule."""
        assert_(len(args) == 1, "Unexpected parsing error.")
        constant = self._constants_by_name.get(name(args[0]), None)
        if constant is None:
            raise ParseError(f"Constant '{args[0]}' not defined.")
        return constant

    def _formula_skeleton(self, args) -> Sequence[Variable]:
        """Process the '_formula_skeleton' rule."""
        variable_data: Tuple[Tuple[str, Set[str]], ...] = args[2]
        variables: List[Variable] = [
            Variable(var_name, tags) for var_name, tags in variable_data
        ]
        return variables

    def atomic_formula_skeleton(self, args):
        """Process the 'atomic_formula_skeleton' rule."""
        predicate_name = args[1]
        variables = self._formula_skeleton(args)
        return Predicate(predicate_name, *variables)

    def atomic_function_skeleton(self, args):
        """Process the 'atomic_function_skeleton' rule."""
        if args[1] == Symbols.TOTAL_COST.value:
            if not bool({Requirements.ACTION_COSTS}):
                raise PDDLMissingRequirementError(Requirements.ACTION_COSTS)
            return NumericFunction("total-cost")
        function_name = args[1]
        variables = self._formula_skeleton(args)
        return NumericFunction(function_name, *variables)

    def f_exp(self, args):
        """Process the 'f_exp' rule."""
        if len(args) == 1:
            if isinstance(args[0], ObjectFunction):
                raise PDDLParsingError(
                    "Object fluent cannot be used in a numeric expression."
                )
            if isinstance(args[0], FunctionExpression):
                return args[0]
            return NumericValue(args[0])
        op = None
        if args[1] == Symbols.MINUS.value:
            n = len(args[2:-1])
            op = UnaryMinus if n == 1 else Minus
        if args[1] == Symbols.PLUS.value:
            op = Plus
        if args[1] == Symbols.TIMES.value:
            op = Times
        if args[1] == Symbols.DIVIDE.value:
            op = Divide
        return (
            op(*args[2:-1])
            if op is not None
            else PDDLParsingError("Operator not recognized")
        )

    def f_head(self, args):
        """Process a numeric f-head (bare name or function application)."""
        value = args[0]
        if isinstance(value, ObjectFunction):
            # Standalone problem parsing has no :functions table, so an
            # untyped function application is treated as numeric here.
            if not self._functions_by_name and not value.type_tags:
                return NumericFunction(value.name, *value.terms)
            raise PDDLParsingError(
                f"Object fluent '{value.name}' cannot be used in a numeric expression."
            )
        if isinstance(value, NumericFunction):
            return value
        return self._resolver.resolve_name(value, numeric=True)

    def function_application(self, args):
        """Resolve (<name> <term>*) to a numeric or object function call."""
        function_name = args[1]
        terms = tuple(self._term(t) for t in args[2:-1])
        return self._resolver.resolve_function_application(function_name, terms)

    def typed_list_name(self, args) -> Dict[name, Optional[name]]:
        """Process the 'typed_list_name' rule."""
        try:
            types_index = TypedListParser.parse_typed_list(args)
            return types_index.get_typed_list_of_names()
        except ValueError as e:
            raise self._raise_typed_list_parsing_error(args, e) from e

    def typed_list_variable(self, args) -> Tuple[Tuple[name, Set[name]], ...]:
        """
        Process the 'typed_list_variable' rule.

        Return a dictionary with as keys the terms and as value a set of types for each name.

        :param args: the argument of this grammar rule
        :return: a typed list (variable), i.e. a mapping from variables to the supported types
        """
        try:
            types_index = TypedListParser.parse_typed_list(args, allow_duplicates=True)
            return types_index.get_typed_list_of_variables()
        except ValueError as e:
            raise self._raise_typed_list_parsing_error(args, e) from e

    def f_typed_list_atomic_function_skeleton(self, args):
        """Process the 'f_typed_list_atomic_function_skeleton' rule."""
        try:
            types_index = TypedListParser.parse_typed_list(args)
            return types_index.get_typed_list_of_functions()
        except ValueError as e:
            raise self._raise_typed_list_parsing_error(args, e) from e

    def _raise_typed_list_parsing_error(self, args, exception) -> PDDLParsingError:
        string_list = [
            list(map(str, arg)) if isinstance(arg, (list, tuple)) else str(arg)
            for arg in args
        ]
        return PDDLParsingError(
            f"error while parsing tokens {string_list}: {str(exception)}"
        )

    def type_def(self, args):
        """Parse the 'type_def' rule."""
        assert_(len(args) != 0, "unexpected parser state: empty type_def")

        if len(args) == 1:
            # single-typed type-def, return
            return args

        # if we are here, type_def is of the form (either t1 ... tn)
        # ignore first and last tokens since they are brackets.
        either_keyword, types = args[1], args[2:-1]
        assert_(str(either_keyword) == Symbols.EITHER.value)
        return types

    def _has_requirement(self, requirement: Requirements) -> bool:
        """Check whether a requirement is satisfied by the current state of the domain parsing."""
        # Requirement enforcement is disabled for standalone problem parsing, in
        # which case every requirement is treated as satisfied
        return (
            not self._enforce_requirements or requirement in self._extended_requirements
        )

    def _check_subtypes(
        self, type_tags_left: AbstractSet[name], type_tags_right: AbstractSet[name]
    ):
        """Check that each type tag in the left set is a subtype of (one of) the type tags of the right."""
        if len(type_tags_right) == 0:
            # 'object' type includes everything
            return

        # for each left type, navigate the type hierarchy until we find a type in the right set, or fail
        for left_type in type_tags_left:
            current_type = left_type
            parent_type: Optional[name] = left_type
            while parent_type is not None and parent_type not in type_tags_right:
                parent_type = self.types_hierarchy.get(current_type, None)

            if parent_type is None:
                raise PDDLParsingError(
                    f"Type '{left_type}' not found in types: '{type_tags_right}'."
                )


class DomainParser(BaseParser[Domain]):
    """PDDL domain parser class."""

    transformer_cls = DomainTransformer
    start_symbol = "domain"
