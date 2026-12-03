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

"""This module contains the tests for the numeric/object parsing Resolver class."""

from textwrap import dedent

import pytest

from pddl.exceptions import PDDLMissingRequirementError, PDDLParsingError
from pddl.logic.functions import (
    Assign,
    Decrease,
    DurationVariable,
    Increase,
    NumericFunction,
    NumericValue,
    ObjectAssign,
    ObjectFunction,
    Plus,
    ScaleDown,
    ScaleUp,
    Undefined,
)
from pddl.logic.functions import (
    EqualTo as FunctionEqualTo,
)
from pddl.logic.predicates import EqualTo, Predicate
from pddl.logic.terms import Constant, Variable
from pddl.parser.domain import DomainParser, DomainTransformer
from pddl.parser.problem import ProblemParser
from pddl.requirements import Requirements

# ---------------------------------------------------------------------------
# Resolver unit tests
# ---------------------------------------------------------------------------
UNIT_FUNCTIONS = {
    "f": NumericFunction("f"),
    "g": NumericFunction("g"),
    "n1": NumericFunction("n1", Variable("x", {"t"})),
    "loc": ObjectFunction("loc", type_tags={"t"}),
    "other": ObjectFunction("other", type_tags={"t"}),
}
UNIT_CONSTANTS = {
    "c": Constant("c", type_tag="t"),
    "d": Constant("d", type_tag="t"),
}
UNIT_REQUIREMENTS = {
    Requirements.NUMERIC_FLUENTS,
    Requirements.OBJECT_FLUENTS,
    Requirements.TYPING,
    Requirements.EQUALITY,
}


def make_resolver(*, functions=None, constants=None, requirements=None, enforce=True):
    """Build a resolver with an explicit symbol table."""
    transformer = DomainTransformer(enforce_requirements=enforce)
    if requirements is not None:
        transformer.set_requirements(set(requirements))
    if functions:
        transformer.set_functions(functions)
    if constants:
        transformer.set_constants(constants)
    return transformer._resolver


@pytest.fixture
def resolver():
    """Resolve numeric and object functions, constants, and requirements."""
    return make_resolver(
        functions=UNIT_FUNCTIONS,
        constants=UNIT_CONSTANTS,
        requirements=UNIT_REQUIREMENTS,
    )


def test_unit_resolve_function_application_numeric(resolver):
    """Test that a declared numeric function application resolves to a NumericFunction."""
    assert resolver.resolve_function_application("f", ()) == NumericFunction("f")


def test_unit_resolve_function_application_object(resolver):
    """Test that a declared object function resolves to an ObjectFunction with its return type tags."""
    result = resolver.resolve_function_application("loc", ())
    assert isinstance(result, ObjectFunction)
    assert result.type_tags == {"t"}


def test_unit_resolve_function_application_undeclared(resolver):
    """Test that an undeclared function application is rejected."""
    with pytest.raises(PDDLParsingError, match="Function 'nope' is not declared."):
        resolver.resolve_function_application("nope", ())


def test_unit_resolve_function_application_wrong_arity(resolver):
    """Test that a function application with the wrong number of arguments is rejected."""
    with pytest.raises(
        PDDLParsingError, match="Function 'n1' expects 1 arguments, got 0."
    ):
        resolver.resolve_function_application("n1", ())


def test_unit_resolve_function_application_object_requires_object_fluents():
    """Test that an object function application requires :object-fluents."""
    resolver = make_resolver(
        functions={"loc": ObjectFunction("loc", type_tags={"t"})},
        requirements={Requirements.TYPING},
    )
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :object-fluents not found.",
    ):
        resolver.resolve_function_application("loc", ())


def test_unit_resolve_name_numeric_and_object(resolver):
    """Test that a bare name resolves according to its declaration."""
    assert resolver.resolve_name("f") == NumericFunction("f")
    assert isinstance(resolver.resolve_name("loc"), ObjectFunction)
    assert resolver.resolve_name("c") == Constant("c")


def test_unit_resolve_name_forced_context(resolver):
    """Test that forcing a numeric/object context rejects an incompatible declaration."""
    with pytest.raises(
        PDDLParsingError,
        match="Numeric function 'f' cannot be used as an object value.",
    ):
        resolver.resolve_name("f", numeric=False)
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent 'loc' cannot be used in a numeric expression.",
    ):
        resolver.resolve_name("loc", numeric=True)
    with pytest.raises(
        PDDLParsingError, match="Constant 'c' cannot be used in a numeric expression."
    ):
        resolver.resolve_name("c", numeric=True)


def test_unit_resolve_name_unknown_and_arity(resolver):
    """Test that an unknown bare name and a nonzero-arity bare name are rejected."""
    with pytest.raises(
        PDDLParsingError, match="Name 'nope' is neither a constant nor a function."
    ):
        resolver.resolve_name("nope")
    with pytest.raises(PDDLParsingError, match="Function 'n1' requires 1 arguments."):
        resolver.resolve_name("n1")


def test_unit_resolve_name_standalone_fallback():
    """Test that standalone name resolution remains permissive when symbol table is absent."""
    resolver = make_resolver(requirements=set())
    assert resolver.resolve_name("f", numeric=True) == NumericFunction("f")
    assert resolver.resolve_name("c", numeric=False) == Constant("c")


def test_unit_resolve_numeric_operand(resolver):
    """Test that numeric values/numeric functions/arithmetic expr are accepted as numeric operands."""
    assert resolver.resolve_numeric_operand(NumericValue(1)) == NumericValue(1)
    assert resolver.resolve_numeric_operand("f") == NumericFunction("f")
    expression = Plus(NumericValue(1), NumericValue(2))
    assert resolver.resolve_numeric_operand(expression) is expression


def test_unit_resolve_numeric_operand_rejections(resolver):
    """Test that constants/variables/object functions are rejected as numeric operands."""
    with pytest.raises(
        PDDLParsingError, match="Constant 'c' cannot be used in a numeric expression."
    ):
        resolver.resolve_numeric_operand(Constant("c"))
    with pytest.raises(
        PDDLParsingError, match="Variable is not allowed in a numeric expression."
    ):
        resolver.resolve_numeric_operand(Variable("x"))
    with pytest.raises(
        PDDLParsingError, match="Object fluent cannot be used in a numeric expression."
    ):
        resolver.resolve_numeric_operand(ObjectFunction("loc"))


def test_unit_resolve_numeric_value_duration_context(resolver):
    """Test that ?duration is accepted only in durative contexts."""
    assert isinstance(
        resolver.resolve_numeric_value(DurationVariable(), durative=True),
        DurationVariable,
    )
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        resolver.resolve_numeric_value(DurationVariable(), durative=False)
    nested = Plus(DurationVariable(), NumericValue(1))
    # Including inside nested arithmetic
    assert resolver.resolve_numeric_value(nested, durative=True) is nested
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        resolver.resolve_numeric_value(nested, durative=False)


def test_unit_resolve_numeric_value_rejections(resolver):
    """Test that undefined/variables/object function/constants rejected as numeric assign values."""
    with pytest.raises(
        PDDLParsingError, match="'undefined' is only valid for object fluents."
    ):
        resolver.resolve_numeric_value(Undefined(), durative=False)
    with pytest.raises(
        PDDLParsingError, match="Numeric assignment cannot use a variable as a value."
    ):
        resolver.resolve_numeric_value(Variable("x"), durative=False)
    with pytest.raises(
        PDDLParsingError, match="Object fluent cannot be assigned to a numeric fluent."
    ):
        resolver.resolve_numeric_value(ObjectFunction("loc"), durative=False)
    with pytest.raises(
        PDDLParsingError, match="Constant 'c' cannot be used in a numeric expression."
    ):
        resolver.resolve_numeric_value(Constant("c"), durative=False)


def test_unit_resolve_object_value(resolver):
    """Test that object terms and bare object names resolve as object assign values."""
    for value in (Constant("c"), Variable("x"), ObjectFunction("loc"), Undefined()):
        assert resolver.resolve_object_value(value) == value
    assert resolver.resolve_object_value("c") == Constant("c")
    assert isinstance(resolver.resolve_object_value("loc"), ObjectFunction)


def test_unit_resolve_object_value_rejects_numeric(resolver):
    """Test that numeric expr and numeric function names are rejected as object assign values."""
    for value in (
        NumericValue(1),
        NumericFunction("f"),
        DurationVariable(),
        Plus(NumericValue(1), NumericValue(2)),
    ):
        with pytest.raises(
            PDDLParsingError,
            match="Numeric expression cannot be used as an object value.",
        ):
            resolver.resolve_object_value(value)
    with pytest.raises(
        PDDLParsingError,
        match="Numeric function 'f' cannot be used as an object value.",
    ):
        resolver.resolve_object_value("f")


def test_unit_resolve_equality_kinds(resolver):
    """Test that equality resolves to object or numeric equality according to its operands."""
    assert isinstance(resolver.resolve_equality(Constant("c"), Constant("d")), EqualTo)
    assert isinstance(resolver.resolve_equality("c", "d"), EqualTo)
    assert isinstance(
        resolver.resolve_equality(ObjectFunction("loc"), ObjectFunction("other")),
        EqualTo,
    )
    assert isinstance(
        resolver.resolve_equality(NumericFunction("f"), NumericFunction("g")),
        FunctionEqualTo,
    )
    assert isinstance(resolver.resolve_equality("f", "g"), FunctionEqualTo)


def test_unit_resolve_equality_rejections(resolver):
    """Test that mixed, constant vs numeric, variable vs numeric and duration equality are rejected."""
    with pytest.raises(
        PDDLParsingError, match="onstant 'c' cannot be used in a numeric expression."
    ):
        resolver.resolve_equality(Constant("c"), NumericValue(1))
    with pytest.raises(
        PDDLParsingError, match="Constant 'c' cannot be used in a numeric expression."
    ):
        resolver.resolve_equality(NumericValue(1), Constant("c"))
    with pytest.raises(
        PDDLParsingError, match="Cannot mix object and numeric equality."
    ):
        resolver.resolve_equality(ObjectFunction("loc"), NumericValue(1))
    with pytest.raises(
        PDDLParsingError, match="Variable is not allowed in numeric equality."
    ):
        resolver.resolve_equality(Variable("x"), NumericValue(1))
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        resolver.resolve_equality(DurationVariable(), NumericValue(1))


def test_unit_resolve_equality_requirements():
    """Test that object/numeric equality enforce :equality and :numeric-fluents."""
    resolver = make_resolver(
        functions=UNIT_FUNCTIONS,
        constants=UNIT_CONSTANTS,
        requirements={Requirements.TYPING},
    )
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :equality not found.",
    ):
        resolver.resolve_equality(Constant("c"), Constant("d"))

    resolver = make_resolver(
        functions={"f": NumericFunction("f"), "g": NumericFunction("g")},
        requirements={Requirements.TYPING, Requirements.EQUALITY},
    )
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :numeric-fluents not found.",
    ):
        resolver.resolve_equality(NumericFunction("f"), NumericFunction("g"))


def test_unit_resolve_equality_standalone_heuristic():
    """Test that standalone parsing treats untyped object function next to numeric value as numeric."""
    resolver = make_resolver(requirements=set(), enforce=False)
    assert isinstance(
        resolver.resolve_equality(ObjectFunction("f"), NumericValue(1)),
        FunctionEqualTo,
    )


def test_unit_resolve_init_kinds(resolver):
    """Test that init equality resolves numeric and object cases correctly."""
    assert isinstance(resolver.resolve_init(NumericFunction("f"), 0), FunctionEqualTo)
    assert isinstance(resolver.resolve_init(NumericFunction("f"), "g"), FunctionEqualTo)
    object_result = resolver.resolve_init(ObjectFunction("loc"), "c")
    assert isinstance(object_result, EqualTo)
    assert object_result.right == Constant("c")
    object_function_result = resolver.resolve_init(ObjectFunction("loc"), "other")
    assert isinstance(object_function_result, EqualTo)
    assert isinstance(object_function_result.right, ObjectFunction)


def test_unit_resolve_init_standalone():
    """Test that standalone init parsing preserves object reading for a name RHS."""
    resolver = make_resolver(requirements=set(), enforce=False)
    assert isinstance(resolver.resolve_init(NumericFunction("f"), 0), FunctionEqualTo)
    result = resolver.resolve_init(NumericFunction("f"), "c")
    assert isinstance(result, EqualTo)
    assert isinstance(result.left, ObjectFunction)


def test_unit_resolve_init_rejections(resolver):
    """Test that mixed, undeclared, and wrong-arity init equalities are rejected."""
    with pytest.raises(
        PDDLParsingError,
        match="Cannot mix numeric and object equality: 'f' is numeric but 'c' is an object.",
    ):
        resolver.resolve_init(NumericFunction("f"), "c")
    with pytest.raises(
        PDDLParsingError,
        match="Cannot mix object and numeric equality: 'loc' is an object but 'f' is numeric.",
    ):
        resolver.resolve_init(ObjectFunction("loc"), "f")
    with pytest.raises(
        PDDLParsingError,
        match="Cannot mix object and numeric equality: 'loc' is an object but 0 is a number.",
    ):
        resolver.resolve_init(ObjectFunction("loc"), 0)
    with pytest.raises(PDDLParsingError, match="Function 'nope' is not declared."):
        resolver.resolve_init(NumericFunction("nope"), 0)
    with pytest.raises(
        PDDLParsingError, match="Function 'n1' expects 1 arguments, got 0."
    ):
        resolver.resolve_init(NumericFunction("n1"), 0)
    with pytest.raises(PDDLParsingError, match="Function 'n1' requires 1 arguments."):
        resolver.resolve_init(NumericFunction("f"), "n1")


def test_unit_resolve_init_object_does_not_require_equality():
    """Test that object init equality is enabled by :object-fluents alone."""
    resolver = make_resolver(
        functions={"loc": ObjectFunction("loc", type_tags={"t"})},
        constants={"c": Constant("c", type_tag="t")},
        requirements={Requirements.TYPING, Requirements.OBJECT_FLUENTS},
    )
    result = resolver.resolve_init(ObjectFunction("loc"), "c")
    assert isinstance(result, EqualTo)


def test_unit_resolve_assignment_numeric(resolver):
    """Test that numeric assignment accepts numeric targets, bare targets, and arithmetic values."""
    assert isinstance(
        resolver.resolve_assignment("assign", NumericFunction("f"), NumericValue(3)),
        Assign,
    )
    assert isinstance(
        resolver.resolve_assignment("assign", "f", NumericValue(3)), Assign
    )
    assert isinstance(
        resolver.resolve_assignment(
            "assign", NumericFunction("f"), Plus(NumericValue(1), NumericValue(2))
        ),
        Assign,
    )


@pytest.mark.parametrize(
    "operator, expected",
    [
        ("increase", Increase),
        ("decrease", Decrease),
        ("scale-up", ScaleUp),
        ("scale-down", ScaleDown),
    ],
)
def test_unit_resolve_assignment_operator_dispatch(resolver, operator, expected):
    """Test that increase, decrease, scale-up, scale-down produce correct effect classes."""
    result = resolver.resolve_assignment(
        operator, NumericFunction("f"), NumericValue(1)
    )
    assert isinstance(result, expected)


def test_unit_resolve_assignment_object(resolver):
    """Test that object assignment accepts object terms, variables, object functions, and undefined."""
    for value in (Constant("c"), Variable("x"), ObjectFunction("other"), Undefined()):
        assert isinstance(
            resolver.resolve_assignment("assign", ObjectFunction("loc"), value),
            ObjectAssign,
        )


def test_unit_resolve_assignment_rejections(resolver):
    """Test that invalid assignment targets, operators, and values are rejected."""
    with pytest.raises(
        PDDLParsingError, match="Object fluent target must be parenthesized."
    ):
        resolver.resolve_assignment("assign", "loc", Constant("c"))
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent 'loc' only supports the 'assign' operator.",
    ):
        resolver.resolve_assignment("increase", ObjectFunction("loc"), NumericValue(1))
    with pytest.raises(
        PDDLParsingError, match="'undefined' is only valid for object fluents."
    ):
        resolver.resolve_assignment("assign", NumericFunction("f"), Undefined())
    with pytest.raises(
        PDDLParsingError, match="Numeric assignment cannot use a variable as a value."
    ):
        resolver.resolve_assignment("assign", NumericFunction("f"), Variable("x"))
    with pytest.raises(
        PDDLParsingError, match="Object fluent cannot be assigned to a numeric fluent."
    ):
        resolver.resolve_assignment(
            "assign", NumericFunction("f"), ObjectFunction("loc")
        )
    with pytest.raises(
        PDDLParsingError, match="Numeric expression cannot be used as an object value."
    ):
        resolver.resolve_assignment("assign", ObjectFunction("loc"), NumericValue(1))
    with pytest.raises(
        PDDLParsingError, match="Name 'nope' is neither a constant nor a function."
    ):
        resolver.resolve_assignment("assign", "nope", NumericValue(1))
    with pytest.raises(PDDLParsingError, match="Invalid assignment target"):
        resolver.resolve_assignment("assign", Constant("c"), NumericValue(1))


def test_unit_resolve_assignment_requirements():
    """Test that numeric and object assignments enforce their respective requirements."""
    resolver = make_resolver(
        functions={"f": NumericFunction("f")},
        requirements={Requirements.TYPING},
    )
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :numeric-fluents not found.",
    ):
        resolver.resolve_assignment("assign", NumericFunction("f"), NumericValue(1))

    resolver = make_resolver(
        functions={"loc": ObjectFunction("loc", type_tags={"t"})},
        constants={"c": Constant("c", type_tag="t")},
        requirements={Requirements.TYPING},
    )
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :object-fluents not found.",
    ):
        resolver.resolve_assignment("assign", ObjectFunction("loc"), Constant("c"))


def test_unit_resolve_assignment_total_cost(resolver):
    """Test that total-cost supports increase and rejects assign."""
    assert isinstance(
        resolver.resolve_assignment(
            "increase", NumericFunction("total-cost"), NumericValue(1)
        ),
        Increase,
    )
    with pytest.raises(
        PDDLParsingError,
        match="'total-cost' may only be used with the 'increase' operator.",
    ):
        resolver.resolve_assignment(
            "assign", NumericFunction("total-cost"), NumericValue(1)
        )


def test_unit_resolve_assignment_duration(resolver):
    """Test that durative assignments allow ?duration and reject it in classical/object contexts."""
    assert isinstance(
        resolver.resolve_assignment(
            "assign", NumericFunction("f"), DurationVariable(), durative=True
        ),
        Assign,
    )
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        resolver.resolve_assignment(
            "assign", NumericFunction("f"), DurationVariable(), durative=False
        )
    assert isinstance(
        resolver.resolve_assignment(
            "assign",
            NumericFunction("f"),
            Plus(DurationVariable(), NumericValue(1)),
            durative=True,
        ),
        Assign,
    )
    with pytest.raises(
        PDDLParsingError, match="Numeric expression cannot be used as an object value."
    ):
        resolver.resolve_assignment(
            "assign", ObjectFunction("loc"), DurationVariable(), durative=True
        )


def test_unit_resolve_init_numeric_rhs_requires_numeric_lhs(resolver):
    """Test that a numeric :init RHS requires a numeric-function LHS."""
    with pytest.raises(PDDLParsingError, match="Invalid numeric :init equality"):
        resolver.resolve_init(Constant("c"), 0)


def test_unit_resolve_init_standalone_numeric_rhs_requires_numeric_lhs():
    """Test that standalone numeric :init also rejects a non-numeric LHS."""
    resolver = make_resolver(requirements=set(), enforce=False)
    with pytest.raises(PDDLParsingError, match="Invalid numeric :init equality"):
        resolver.resolve_init(Constant("c"), 0)


def test_unit_resolve_equality_rejects_nested_duration(resolver):
    """Test that ?duration nested in arithmetic is rejected in equality."""
    expr = Plus(DurationVariable(), NumericValue(1))
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        resolver.resolve_equality(expr, NumericValue(2))


# ---------------------------------------------------------------------------
# Parser integration tests
# ---------------------------------------------------------------------------


# numeric assignments
@pytest.mark.parametrize(
    "effect, expected",
    [
        ("(assign f 3)", Assign),
        ("(assign (f) 3)", Assign),
        ("(assign f (+ f 1))", Assign),
        ("(assign (f) (+ (f) 1))", Assign),
        ("(assign f g)", Assign),
        ("(assign (f) (g))", Assign),
        ("(increase f 3)", Increase),
        ("(increase (f) 3)", Increase),
        ("(decrease (f) 3)", Decrease),
        ("(scale-up (f) 3)", ScaleUp),
        ("(scale-down (f) 3)", ScaleDown),
    ],
)
def test_numeric_assignment_forms(effect: str, expected: type) -> None:
    """Test that numeric assignment forms parse to expected effect classes."""
    domain = DomainParser()(
        dedent(f"""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f) (g))
        (:action a
            :parameters ()
            :effect {effect}
        )
    )
    """)
    )
    assert isinstance(next(iter(domain.actions)).effect, expected)


def test_numeric_assignment_requires_numeric_fluents() -> None:
    """Test that numeric assignment requires :numeric-fluents."""
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :numeric-fluents not found.",
    ):
        DomainParser()(
            dedent("""
        (define (domain test)
            (:functions (f))
            (:action a
                :parameters ()
                :effect (increase (f) 1)
            )
        )
        """)
        )


def test_numeric_assignment_unknown_function() -> None:
    """Test that numeric assignment rejects an undeclared function."""
    with pytest.raises(PDDLParsingError, match="Function 'nope' is not declared."):
        DomainParser()(
            dedent("""
        (define (domain test)
            (:requirements :numeric-fluents)
            (:functions (f))
            (:action a
                :parameters ()
                :effect (increase (nope) 1)
            )
        )
        """)
        )


def test_numeric_assignment_wrong_arity() -> None:
    """Test that numeric assignment rejects a call with wrong arity."""
    with pytest.raises(
        PDDLParsingError, match="Function 'n' expects 1 arguments, got 0."
    ):
        DomainParser()(
            dedent("""
        (define (domain test)
            (:requirements :numeric-fluents)
            (:types t)
            (:functions (n ?x - t))
            (:action a
                :parameters ()
                :effect (increase (n) 1)
            )
        )
        """)
        )


# object assignments
@pytest.mark.parametrize(
    "effect",
    [
        "(assign (loc) c)",
        "(assign (loc) (other))",
        "(assign (loc) undefined)",
    ],
)
def test_object_assignment_forms(effect: str) -> None:
    """Test that object assignment forms parse to ObjectAssign."""
    domain = DomainParser()(
        dedent(f"""
    (define (domain test)
        (:requirements :typing :object-fluents)
        (:types t)
        (:constants c - t)
        (:functions (loc) - t (other) - t)
        (:action a
            :parameters ()
            :effect {effect}
        )
    )
    """)
    )
    action_eff = next(iter(domain.actions)).effect
    assert isinstance(action_eff, ObjectAssign)
    assert isinstance(action_eff.function, ObjectFunction)
    assert isinstance(action_eff.value, (Constant, ObjectFunction, Undefined))


def test_object_assignment_requires_object_fluents() -> None:
    """Test that object assignment requires :object-fluents."""
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :object-fluents not found.",
    ):
        DomainParser()(
            dedent("""
        (define (domain test)
            (:requirements :typing)
            (:types t)
            (:functions (loc) - t)
            (:action a
                :parameters ()
                :effect (assign (loc) undefined)
            )
        )
        """)
        )


def test_object_assignment_bare_target_rejected() -> None:
    """Test that an object assignment target must be parenthesized."""
    with pytest.raises(
        PDDLParsingError, match="Object fluent target must be parenthesized."
    ):
        DomainParser()(
            dedent("""
        (define (domain test)
            (:requirements :typing :object-fluents)
            (:types t)
            (:constants c - t)
            (:functions (loc) - t)
            (:action a
                :parameters ()
                :effect (assign loc c)
            )
        )
        """)
        )


def test_object_assignment_wrong_operator() -> None:
    """Test that object assignment rejects non-assign operators."""
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent 'loc' only supports the 'assign' operator.",
    ):
        DomainParser()(
            dedent("""
        (define (domain test)
            (:requirements :typing :object-fluents)
            (:types t)
            (:functions (loc) - t)
            (:action a
                :parameters ()
                :effect (increase (loc) 1)
            )
        )
        """)
        )


@pytest.mark.parametrize(
    "effect, match",
    [
        ("(assign (loc) c)", "Function 'loc' expects 1 arguments, got 0."),
        ("(assign (loc c c) c)", "Function 'loc' expects 1 arguments, got 2."),
        ("(assign (loc c) (other))", "Function 'other' expects 1 arguments, got 0."),
    ],
)
def test_assignment_arity_errors(effect: str, match: str) -> None:
    """Test that object assignment rejects targets and values w/ wrong arity."""
    with pytest.raises(PDDLParsingError, match=match):
        DomainParser()(
            dedent(f"""
        (define (domain test)
            (:requirements :typing :object-fluents)
            (:types t)
            (:constants c - t)
            (:functions (loc ?x - t) - t (other ?x - t) - t)
            (:action a
                :parameters ()
                :effect {effect}
            )
        )
        """)
        )


# durative assignments
@pytest.mark.parametrize(
    "effect",
    [
        "(assign f 3)",
        "(assign (f) 3)",
        "(assign f (+ f 1))",
        "(assign (f) (+ (f) 1))",
        "(assign f ?duration)",
        "(assign (f) ?duration)",
        "(assign (f) (+ ?duration 1))",
        "(increase f 1)",
    ],
)
def test_durative_assignment_forms(effect: str) -> None:
    """Test that durative assignment forms parse + ?duration and nested duration arithmetic."""
    domain = DomainParser()(
        dedent(f"""
    (define (domain test-domain)
        (:requirements :numeric-fluents :durative-actions)
        (:predicates (p))
        (:functions (f))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (at end {effect})
        )
    )
    """)
    )
    assert next(iter(domain.durative_actions)) is not None


def test_duration_variable_rejected_in_classical_action() -> None:
    """Test that ?duration is rejected in classical action effects."""
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        DomainParser()(
            dedent("""
        (define (domain test-domain)
            (:requirements :numeric-fluents)
            (:functions (f))
            (:action a
                :parameters ()
                :effect (assign (f) ?duration)
            )
        )
        """)
        )


# equality
def test_numeric_equality_in_precondition() -> None:
    """Test that numeric equality in precondition resolves to numeric equality."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :numeric-fluents)
        (:functions (f) (g))
        (:action a
            :parameters ()
            :precondition (= (f) (g))
            :effect (increase (f) 1)
        )
    )
    """)
    )
    assert isinstance(next(iter(domain.actions)).precondition, FunctionEqualTo)


def test_object_equality_in_precondition() -> None:
    """Test that object equality in precondition resolves to object equality."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :typing :object-fluents :equality)
        (:types t)
        (:constants c - t)
        (:predicates (p))
        (:functions (loc) - t)
        (:action a
            :parameters ()
            :precondition (= (loc) c)
            :effect (g)
        )
    )
    """)
    )
    assert isinstance(next(iter(domain.actions)).precondition, EqualTo)


def test_mixed_equality_rejected() -> None:
    """Test that equality mixing numeric and object terms is rejected."""
    with pytest.raises(
        PDDLParsingError, match="Cannot mix object and numeric equality."
    ):
        DomainParser()(
            dedent("""
        (define (domain test-domain)
            (:requirements :typing :object-fluents :numeric-fluents)
            (:types t)
            (:predicates (p))
            (:functions (loc) - t (f))
            (:action a
                :parameters ()
                :precondition (= (loc) 1)
                :effect (p)
            )
        )
        """)
        )


def test_object_equality_requires_equality_requirement() -> None:
    """Test that object equality requires :equality."""
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :equality not found.",
    ):
        DomainParser()(
            dedent("""
        (define (domain test-domain)
            (:requirements :typing :object-fluents)
            (:types t)
            (:constants c - t)
            (:predicates (p))
            (:functions (loc) - t)
            (:action a
                :parameters ()
                :precondition (= (loc) c)
                :effect (p)
            )
        )
        """)
        )


# init
def test_init_numeric_function_equality() -> None:
    """Test that init equality b/w two numeric functions is numeric."""
    domain = DomainParser()("""
    (define (domain test-domain)
        (:requirements :numeric-fluents)
        (:functions (f) (g))
    )
    """)
    problem = ProblemParser(domain=domain)("""
    (define (problem test-problem)
        (:domain test-domain)
        (:init (= (f) g))
        (:goal (and))
    )
    """)
    assert isinstance(next(iter(problem.init)), FunctionEqualTo)


def test_init_object_equality() -> None:
    """Test that init equality for object fluents remains object equality."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :typing :object-fluents :equality)
        (:types t)
        (:constants c - t)
        (:functions (loc) - t)
    )
    """)
    )
    problem = ProblemParser(domain=domain)("""
    (define (problem test-problem)
        (:domain test-domain)
        (:init (= (loc) c))
        (:goal (and))
    )
    """)
    assert isinstance(next(iter(problem.init)), EqualTo)


def test_init_mixed_equality_rejected() -> None:
    """Test that init equality mixing numeric and object terms is rejected."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :typing :object-fluents :numeric-fluents)
        (:types t)
        (:constants c - t)
        (:functions (f) - number (loc) - t)
    )
    """)
    )
    with pytest.raises(
        PDDLParsingError,
        match="Cannot mix numeric and object equality: 'f' is numeric but 'c' is an object.",
    ):
        ProblemParser(domain=domain)("""
        (define (problem test-problem)
            (:domain test-domain)
            (:init (= (f) c))
            (:goal (and))
        )
        """)


def test_init_undeclared_lhs_rejected() -> None:
    """Test that init equality w/ an undeclared LH function is rejected."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :numeric-fluents)
        (:functions (f))
    )
    """)
    )
    with pytest.raises(PDDLParsingError, match="Function 'nope' is not declared."):
        ProblemParser(domain=domain)("""
        (define (problem test-problem)
            (:domain test-domain)
            (:init (= (nope) 0))
            (:goal (and))
        )
        """)


def test_standalone_problem_init_still_parses_object_reading() -> None:
    """Test that standalone problem init keeps object reading for a name RHS."""
    problem = ProblemParser()("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :typing :fluents)
        (:objects p1 - package l1 - location)
        (:init (= (location-of p1) l1))
        (:goal (and))
    )
    """)
    assert any(isinstance(formula, EqualTo) for formula in problem.init)


# function applications in terms and numeric contexts
def test_object_function_application_as_predicate_term() -> None:
    """Test that object function applications are accepted as predicate terms."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :typing :object-fluents)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (loc) - t)
        (:action a
            :parameters ()
            :precondition (p (loc))
            :effect (p (loc))
        )
    )
    """)
    )
    action_pre = next(iter(domain.actions)).precondition
    action_eff = next(iter(domain.actions)).effect
    assert action_pre is not None
    assert action_eff is not None
    assert isinstance(action_pre, Predicate)
    assert isinstance(action_eff, Predicate)
    assert isinstance(action_pre.terms[0], ObjectFunction)
    assert isinstance(action_eff.terms[0], ObjectFunction)


def test_numeric_function_application_as_predicate_term_rejected() -> None:
    """Test that numeric function applications are rejected as predicate terms."""
    with pytest.raises(
        PDDLParsingError, match="Numeric function cannot be used as a term."
    ):
        DomainParser()(
            dedent("""
        (define (domain test-domain)
            (:requirements :typing :numeric-fluents)
            (:types t)
            (:predicates (p ?x - t))
            (:functions (f))
            (:action a
                :parameters ()
                :precondition (p (f))
                :effect (p (f))
            )
        )
        """)
        )


def test_undeclared_function_application_rejected() -> None:
    """Test that undeclared function applications are rejected in predicate terms."""
    with pytest.raises(PDDLParsingError, match="Function 'nope' is not declared."):
        DomainParser()(
            dedent("""
        (define (domain test-domain)
            (:requirements :typing :numeric-fluents)
            (:types t)
            (:predicates (p ?x - t))
            (:functions (f))
            (:action a
                :parameters ()
                :precondition (p (nope))
                :effect (p (f))
            )
        )
        """)
        )


# metrics / special symbols
def test_metric_total_time_still_parses() -> None:
    """Test that total-time remains accepted in metric expressions."""
    problem = ProblemParser()("""
    (define (problem test-problem)
        (:domain test-domain)
        (:init)
        (:goal (and))
        (:metric minimize total-time)
    )
    """)
    assert problem.metric is not None
