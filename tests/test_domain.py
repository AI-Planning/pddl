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

"""This module contains tests for a PDDL domain."""

import copy
import pickle  # nosec
import re
from typing import FrozenSet, cast

import pytest

from pddl._validation import Functions, TypeChecker, Types
from pddl.action import Action
from pddl.core import Domain
from pddl.custom_types import name
from pddl.durative_action import DurativeAction
from pddl.exceptions import PDDLValidationError
from pddl.logic import Constant, Variable
from pddl.logic.base import And, Not
from pddl.logic.functions import (
    Decrease,
    GreaterEqualThan,
    GreaterThan,
    Increase,
    LesserEqualThan,
    LesserThan,
    Minus,
    NumericFunction,
    NumericValue,
    ObjectAssign,
    ObjectFunction,
    UnaryMinus,
)
from pddl.logic.functions import EqualTo as FunctionEqualTo
from pddl.logic.helpers import constants, variables
from pddl.logic.predicates import DerivedPredicate, Predicate
from pddl.logic.temporal import (
    Duration,
    SimpleDurationConstraint,
    TimedCondition,
    TimedEffect,
    TimeSpecifier,
)
from pddl.parser.symbols import Symbols
from pddl.requirements import Requirements
from tests.conftest import pddl_objects_domains


@pytest.mark.parametrize("domain_obj", pddl_objects_domains)
def test_pickle_domain(domain_obj: Domain) -> None:
    """Test that domain objects can be pickled correctly."""
    domain_obj_bytes = pickle.dumps(domain_obj)  # nosec
    actual_domain_obj = pickle.loads(domain_obj_bytes)  # nosec
    assert domain_obj == actual_domain_obj


@pytest.mark.parametrize("domain_obj", pddl_objects_domains)
def test_deepcopy_domain(domain_obj: Domain) -> None:
    """Test that domain objects can be deepcopied correctly."""
    new_domain_obj = copy.deepcopy(domain_obj)
    assert domain_obj == new_domain_obj


class TestDomainEmpty:
    """Test the empty domain."""

    def setup_method(self):
        """Set up the tests."""
        self.domain = Domain("empty_domain")

    def test_name(self):
        """Test the name getter."""
        assert self.domain.name == "empty_domain"

    def test_requirements(self):
        """Test the requirements getter."""
        assert self.domain.requirements == set()

    def test_constants(self):
        """Test the constants getter."""
        assert self.domain.constants == set()

    def test_predicates(self):
        """Test the predicates getter."""
        assert self.domain.predicates == set()

    def test_actions(self):
        """Test the actions getter."""
        assert self.domain.actions == set()


def test_build_simple_domain():
    """Test a simple PDDL domain."""
    a, b, c = constants("a b c")
    x, y, z = variables("x y z")
    p = Predicate("p", x, y, z)
    action_1 = Action("action_1", [x, y, z], precondition=p, effect=Not(p))
    domain = Domain(
        "simple_domain", constants={a, b, c}, predicates={p}, actions={action_1}
    )

    assert domain


def test_build_domain_with_action_without_precondition_or_effect():
    """Test a domain whose actions leave out the optional precondition or effect."""
    x = Variable("x")
    p = Predicate("p", x)
    domain = Domain(
        "simple_domain",
        predicates={p},
        actions={
            Action("only_precondition", [x], precondition=p),
            Action("only_effect", [x], effect=p),
            Action("neither", [x]),
        },
    )
    assert len(domain.actions) == 3


def test_build_simple_domain_with_derived_predicates():
    """Test a simple PDDL domain with derived predicates."""
    x, y, z = variables("x y z")
    p = Predicate("p", x, y, z)
    q = Predicate("q")
    r = Predicate("r")
    dp = DerivedPredicate(p, And(q, r))
    action_1 = Action("action_1", [x, y, z], precondition=p, effect=Not(p))
    domain = Domain(
        "simple_domain",
        predicates={p},
        derived_predicates={dp},
        actions={action_1},
    )
    assert domain


def test_build_domain_with_numeric_fluents():
    """Test a PDDL domain with simple numeric fluents."""
    x, y, z = variables("x y z")
    p = Predicate("p", x, y, z)
    q = Predicate("q")
    r = Predicate("r")
    func1 = NumericFunction("f1", x, y)
    func2 = NumericFunction("f2")
    func3 = NumericFunction("f3")
    action_1 = Action(
        "action_1",
        [x, y, z],
        precondition=p
        & FunctionEqualTo(func1, NumericValue(0))
        & GreaterThan(func2, NumericValue(1))
        & LesserThan(func3, NumericValue(5)),
        effect=Not(p) | q,
    )
    action_2 = Action(
        "action_2",
        [x, y, z],
        precondition=r
        & GreaterEqualThan(func1, NumericValue(1))
        & LesserEqualThan(func2, NumericValue(5)),
        effect=Not(p) | q,
    )
    domain = Domain(
        "domain_with_numeric",
        requirements={Requirements.NUMERIC_FLUENTS},
        predicates={p},
        functions={func1: None, func2: None, func3: None},
        actions={action_1, action_2},
    )
    assert domain


def test_build_domain_with_action_cost():
    """Test a PDDL domain with action costs."""
    x, y, z = variables("x y z")
    p = Predicate("p", x, y, z)
    q = Predicate("q")
    r = Predicate("r")
    cost1 = NumericFunction("cost1", x, y)
    cost2 = NumericFunction("cost2")
    action_1 = Action(
        "action_1",
        [x, y, z],
        precondition=p
        & FunctionEqualTo(cost1, NumericValue(0))
        & GreaterThan(cost2, NumericValue(1)),
        effect=Not(p) & Increase(cost1, NumericValue(1)),
    )
    action_2 = Action(
        "action_2",
        [x, y, z],
        precondition=r & GreaterEqualThan(cost1, NumericValue(1)),
        effect=(Not(p) | q) & Decrease(cost2, NumericValue(1)),
    )
    domain = Domain(
        "domain_with_numeric",
        requirements={Requirements.NUMERIC_FLUENTS},
        predicates={p},
        functions={cost1: None, cost2: None},
        actions={action_1, action_2},
    )
    assert domain


def test_build_domain_with_total_cost():
    """Test a PDDL domain with total costs."""
    x, y, z = variables("x y z")
    p = Predicate("p", x, y, z)
    q = Predicate("q")
    total_cost = NumericFunction(Symbols.TOTAL_COST.value)
    action_1 = Action(
        "action_1",
        [x, y, z],
        precondition=p & q,
        effect=Not(p) & Increase(total_cost, NumericValue(1)),
    )
    domain = Domain(
        "domain_with_total_cost",
        requirements={Requirements.ACTION_COSTS},
        predicates={p},
        functions={total_cost: None},
        actions={action_1},
    )
    assert domain


def test_cycles_in_type_defs_not_allowed() -> None:
    """Test that type defs with cycles are not allowed."""
    with pytest.raises(
        PDDLValidationError, match="cycle detected in the type hierarchy: A -> B -> C"
    ):
        Domain(
            "dummy",
            requirements={Requirements.TYPING},
            types={"A": "B", "B": "C", "C": "A"},
        )


def test_object_must_not_be_subtype() -> None:
    """Test that when the `object` type is used as subtype we raise error."""
    my_type = "my_type"
    type_set = {Symbols.OBJECT.value: my_type}

    with pytest.raises(
        PDDLValidationError,
        match=rf"object must not have supertypes, but got 'object' is a subtype of '{my_type}'",
    ):
        Domain("test", requirements={Requirements.TYPING}, types=type_set)  # type: ignore


def test_constants_type_not_available() -> None:
    """Test that when a type of a constant is not declared we raise error."""
    a = Constant("a", type_tag="t1")

    my_type = "my_type"
    type_set = {my_type: None}

    with pytest.raises(
        PDDLValidationError,
        match=rf"types \['t1'\] of term {re.escape(repr(a))} are not in available types {{'{my_type}'}}",
    ):
        Domain(
            "test",
            requirements={Requirements.TYPING},
            constants={a},
            types=type_set,  # type: ignore
        )


def test_predicate_variable_type_not_available() -> None:
    """Test that when a type of a predicate variable is not declared we raise error."""
    x = Variable("a", type_tags={"t1", "t2"})
    p = Predicate("p", x)

    my_type = "my_type"
    type_set = {my_type: None}

    with pytest.raises(
        PDDLValidationError,
        match=rf"types \['t1', 't2'\] of term {re.escape(repr(x))} are not in available types {{'{my_type}'}}",
    ):
        Domain(
            "test",
            requirements={Requirements.TYPING},
            predicates={p},
            types=type_set,  # type: ignore
        )


def test_action_parameter_type_not_available() -> None:
    """Test that when a type of a action parameter is not declared we raise error."""
    x = Variable("a", type_tags={"t1", "t2"})
    action = Action("p", [x])

    my_type = "my_type"
    type_set = {my_type: None}

    with pytest.raises(
        PDDLValidationError,
        match=rf"types \['t1', 't2'\] of term {re.escape(repr(x))} are not in available types {{'{my_type}'}}",
    ):
        Domain(
            "test",
            requirements={Requirements.TYPING},
            actions={action},
            types=type_set,  # type: ignore
        )


def test_derived_predicate_type_not_available() -> None:
    """Test that when a type of a term of a derived predicate is not declared we raise error."""
    x = Variable("a", type_tags={"t1", "t2"})
    p = Predicate("p", x)
    dp = DerivedPredicate(p, And())

    my_type = "my_type"
    type_set = {my_type: None}

    with pytest.raises(
        PDDLValidationError,
        match=rf"type '(t1|t2)' of term {re.escape(repr(x))} in atomic expression {re.escape(repr(p))} is not in "
        f"available types {{'{my_type}'}}",
    ):
        Domain(
            "test",
            requirements={Requirements.TYPING},
            derived_predicates={dp},
            types=type_set,  # type: ignore
        )


def test_build_domain_with_unary_minus() -> None:
    """Test a PDDL domain with unary minus in precondition and effect."""
    f = NumericFunction("f1")
    action = Action(
        "action_1",
        [],
        precondition=GreaterEqualThan(NumericValue(0), UnaryMinus(f)),
        effect=Increase(f, UnaryMinus(NumericValue(1))),
    )
    domain = Domain(
        "domain_with_unary_minus",
        requirements={Requirements.NUMERIC_FLUENTS},
        functions={f: None},
        actions={action},
    )
    assert domain


def test_build_domain_with_binary_minus() -> None:
    """Test a PDDL domain with binary minus in precondition and effect."""
    f1 = NumericFunction("f1")
    f2 = NumericFunction("f2")
    action = Action(
        "action_1",
        [],
        precondition=GreaterEqualThan(NumericValue(0), Minus(f1, f2)),
        effect=Increase(f1, Minus(f2, NumericValue(1))),
    )
    domain = Domain(
        "domain_with_binary_minus",
        requirements={Requirements.NUMERIC_FLUENTS},
        functions={f1: None, f2: None},
        actions={action},
    )
    assert domain


def test_build_domain_with_durative_actions() -> None:
    """Test a PDDL domain with durative actions."""
    x, y = variables("x y")
    p = Predicate("p", x)
    q = Predicate("q", y)
    move = DurativeAction(
        "move",
        parameters=(x, y),
        duration=Duration(
            SimpleDurationConstraint(Symbols.EQUAL.value, NumericValue(1))
        ),
        condition=TimedCondition(TimeSpecifier.START, p),
        effect=TimedEffect(TimeSpecifier.END, q),
    )
    domain = Domain(
        "domain_with_durative_actions",
        requirements={Requirements.DURATIVE_ACTIONS},
        predicates={p, q},
        durative_actions={move},
    )
    assert domain.durative_actions == {move}


def test_pickle_and_deepcopy_domain_with_durative_actions() -> None:
    """Test that a domain with durative actions can be pickled and deepcopied."""
    x, y = variables("x y")
    p = Predicate("p", x)
    q = Predicate("q", y)
    move = DurativeAction(
        "move",
        parameters=(x, y),
        duration=Duration(
            SimpleDurationConstraint(Symbols.EQUAL.value, NumericValue(1))
        ),
        condition=TimedCondition(TimeSpecifier.START, p),
        effect=TimedEffect(TimeSpecifier.END, q),
    )
    domain = Domain(
        "domain_with_durative_actions",
        requirements={Requirements.DURATIVE_ACTIONS},
        predicates={p, q},
        durative_actions={move},
    )
    assert pickle.loads(pickle.dumps(domain)) == domain  # nosec
    assert copy.deepcopy(domain) == domain


def test_domain_with_empty_durative_action_typechecks() -> None:
    """Test that a durative action with None duration/condition/effect passes type checking."""
    action = DurativeAction("a", [])
    domain = Domain(
        "domain_with_empty_durative_action",
        requirements={Requirements.DURATIVE_ACTIONS},
        durative_actions={action},
    )
    assert domain.durative_actions == {action}


def test_object_function_requires_object_return_type() -> None:
    """Test that a programmatic object function must return an object type."""
    with pytest.raises(
        PDDLValidationError, match="object function must have an object return type."
    ):
        Domain(
            "test",
            requirements={Requirements.TYPING, Requirements.OBJECT_FLUENTS},
            types={"t": None},
            functions={ObjectFunction("loc"): None},
        )


def test_numeric_function_requires_number_return_type() -> None:
    """Test that a programmatic numeric function must return number."""
    with pytest.raises(
        PDDLValidationError, match="numeric function must have number return type."
    ):
        Domain(
            "test",
            requirements={
                Requirements.TYPING,
                Requirements.OBJECT_FLUENTS,
                Requirements.NUMERIC_FLUENTS,
            },
            types={"t": None},
            functions={NumericFunction("f"): name("t")},
        )


def test_object_function_key_type_tags_are_normalized() -> None:
    """Test that object-function keys take their type tags from the return type."""
    domain = Domain(
        "test",
        requirements={Requirements.TYPING, Requirements.OBJECT_FLUENTS},
        types={"t": None},
        functions={ObjectFunction("loc"): name("t")},
    )

    function = next(iter(domain.functions))
    assert isinstance(function, ObjectFunction)
    assert function.type_tags == frozenset({name("t")})


def test_type_checker_object_function_requires_object_fluents() -> None:
    """Test that object function terms require :object-fluents."""
    checker = TypeChecker(Types(), set())
    with pytest.raises(
        PDDLValidationError,
        match="object-fluents requirement is not specified, but object fluents are used.",
    ):
        checker.check_type(ObjectFunction("loc", type_tags={"t"}))


def test_type_checker_object_assign_requires_object_fluents() -> None:
    """Test that an object assignments require :object-fluents."""
    checker = TypeChecker(Types(), set())
    with pytest.raises(
        PDDLValidationError,
        match="object-fluents requirement is not specified, but object assignment is used.",
    ):
        checker.check_type(
            ObjectAssign(ObjectFunction("loc", type_tags={"t"}), Constant("c"))
        )


def test_type_checker_object_assign_requires_object_target() -> None:
    """Test that an object assignment target must be an object fluent."""
    checker = TypeChecker(Types(), {Requirements.OBJECT_FLUENTS})
    with pytest.raises(
        PDDLValidationError, match="object assignment target must be an object fluent."
    ):
        checker.check_type(
            ObjectAssign(cast(ObjectFunction, NumericFunction("f")), Constant("c"))
        )


def test_functions_skip_checks_bypasses_validation() -> None:
    """Test that skip_checs keeps the function table w/o validation."""
    functions = Functions({NumericFunction("f"): None}, skip_checks=True)
    assert functions.all_functions == {NumericFunction("f")}


def test_functions_normalizes_set_return_type_and_iterates_kinds() -> None:
    """Test that set return types become frozensets and mixed kinds are checked."""
    functions = Functions(
        {
            NumericFunction("g"): None,
            ObjectFunction("loc"): cast(FrozenSet[name], {"t"}),
        },
        requirements={
            Requirements.NUMERIC_FLUENTS,
            Requirements.OBJECT_FLUENTS,
            Requirements.TYPING,
        },
    )
    object_funcs = [f for f in functions.raw if isinstance(f, ObjectFunction)]
    assert len(object_funcs) == 1
    assert object_funcs[0].type_tags == frozenset({"t"})
