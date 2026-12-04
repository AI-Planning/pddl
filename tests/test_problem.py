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

"""This module contains tests for a PDDL problem."""

import copy
import pickle  # nosec

import pytest

from pddl.core import Domain, Problem
from pddl.exceptions import PDDLValidationError
from pddl.logic.base import And, Not
from pddl.logic.functions import EqualTo as FunctionEqualTo
from pddl.logic.functions import (
    GreaterEqualThan,
    GreaterThan,
    LesserEqualThan,
    LesserThan,
    Metric,
    NumericFunction,
    NumericValue,
    ObjectAssign,
    ObjectFunction,
    Plus,
    UnaryMinus,
)
from pddl.logic.helpers import constants, variables
from pddl.logic.predicates import EqualTo, Predicate
from pddl.logic.temporal import TimedInitialLiteral
from pddl.logic.terms import Constant
from pddl.parser.domain import DomainParser
from pddl.parser.symbols import Symbols
from pddl.requirements import Requirements
from tests.conftest import pddl_objects_problems


@pytest.mark.parametrize("problem_obj", pddl_objects_problems)
def test_pickle_problem(problem_obj: Problem) -> None:
    """Test that problem objects can be pickled correctly."""
    problem_obj_bytes = pickle.dumps(problem_obj)  # nosec
    actual_problem_obj = pickle.loads(problem_obj_bytes)  # nosec
    assert problem_obj == actual_problem_obj


@pytest.mark.parametrize("problem_obj", pddl_objects_problems)
def test_deepcopy_problem(problem_obj: Problem) -> None:
    """Test that problem objects can be deepcopied correctly."""
    new_problem_obj = copy.deepcopy(problem_obj)
    assert problem_obj == new_problem_obj


class TestProblemEmpty:
    """Test the empty problem."""

    def setup_method(self):
        """Set up the tests."""
        self.domain = Domain("empty_domain")
        self.problem = Problem("empty_problem", self.domain)

    def test_name(self):
        """Test the name getter."""
        assert self.problem.name == "empty_problem"

    def test_requirements(self):
        """Test the requirements getter."""
        assert self.problem.requirements == set()

    def test_objects(self):
        """Test the objects getter."""
        assert self.problem.objects == set()

    def test_init(self):
        """Test the init getter."""
        assert self.problem.init == set()

    def test_goal(self):
        """Test the goal getter."""
        assert self.problem.goal == And()


def test_build_simple_problem():
    """Test a simple PDDL problem."""
    x, y, z = variables("x y z")
    o1, o2, o3 = constants("o1 o2 o3")
    p = Predicate("p", x, y, z)
    q = Predicate("q", x, y, z)
    problem = Problem(
        "simple_problem",
        domain_name="simple_domain",
        objects=[o1, o2, o3],
        init={p, Not(q)},
        goal=p & q,
    )
    assert problem


def test_build_problem_with_metric():
    """Test a PDDL problem with metric."""
    x, y = variables("x y")
    o1, o2 = constants("o1 o2")
    p = Predicate("p", x, y)
    q = Predicate("q")
    total_cost = NumericFunction(Symbols.TOTAL_COST.value)
    problem = Problem(
        "simple_problem",
        domain_name="simple_domain",
        objects=[o1, o2],
        init={p, Not(q), FunctionEqualTo(total_cost, 0)},
        goal=p & q,
        metric=Metric([total_cost]),
    )
    assert problem


def test_build_problem_with_metric_list():
    """Test a PDDL problem with two functions and metric."""
    x, y = variables("x y")
    o1, o2 = constants("o1 o2")
    p = Predicate("p", x, y)
    q = Predicate("q")
    cost1 = NumericFunction("cost1", x, y)
    cost2 = NumericFunction("cost2")
    problem = Problem(
        "simple_problem",
        domain_name="simple_domain",
        objects=[o1, o2],
        init={p, Not(q), FunctionEqualTo(cost1, 0), FunctionEqualTo(cost2, 1)},
        goal=p & q & GreaterEqualThan(cost1, 3) & LesserEqualThan(cost2, 10),
        metric=Metric([cost1, cost2], Metric.MAXIMIZE),
    )
    assert problem


def test_build_problem_with_numeric_goal():
    """Test a PDDL problem with numeric fluents in goal."""
    x, y = variables("x y")
    o1, o2 = constants("o1 o2")
    p = Predicate("p", x, y)
    q = Predicate("q")
    cost1 = NumericFunction("cost1", x, y)
    cost2 = NumericFunction("cost2")
    problem = Problem(
        "simple_problem",
        domain_name="simple_domain",
        objects=[o1, o2],
        init={p, Not(q), FunctionEqualTo(cost1, 0), FunctionEqualTo(cost2, 10)},
        goal=p & q & GreaterThan(cost1, 3) & LesserThan(cost2, 10),
    )
    assert problem


def test_problem_check_domain_name_mismatch() -> None:
    """Test domain name check fails when names differ beyond case."""
    domain = Domain("simple_domain")
    problem = Problem("simple_problem", domain_name="SIMPLE_DOMAIN2")

    with pytest.raises(PDDLValidationError, match="Domain names don't match."):
        problem.check(domain)


def test_problem_check_domain_name_case_insensitive_match() -> None:
    """Test domain name check accepts names that only differ by case."""
    domain = Domain("simple_domain")
    problem = Problem("simple_problem", domain_name="SIMPLE_DOMAIN")

    problem.check(domain)


def test_problem_check_domain_requirements_match() -> None:
    """Test problem requirements are subset of a domain's requirements."""
    domain = Domain(
        "simple_domain", requirements=[Requirements.STRIPS, Requirements.EQUALITY]
    )
    problem = Problem(
        "simple_problem",
        domain_name="simple_domain",
        requirements=[Requirements.STRIPS],
    )

    problem.check(domain)


def test_build_problem_with_unary_minus_metric() -> None:
    """Test a PDDL problem with a unary minus metric."""
    total_cost = NumericFunction(Symbols.TOTAL_COST.value)
    problem = Problem(
        "simple_problem",
        domain_name="simple_domain",
        metric=Metric(UnaryMinus(total_cost)),
    )
    assert problem.metric is not None
    assert isinstance(problem.metric.expression, UnaryMinus)


def test_build_problem_with_timed_initial_literals() -> None:
    """Test a PDDL problem with timed initial literals."""
    a = constants("a")[0]
    p = Predicate("p", a)
    problem = Problem(
        "problem_with_time_initial_literals",
        domain_name="test-domain",
        objects=[a],
        init={p, TimedInitialLiteral(5, Not(p))},
        goal=p,
    )
    assert problem.init == {p, TimedInitialLiteral(5, Not(p))}


def test_pickle_problem_with_timed_initial_literals() -> None:
    """Test that a problem with timed initial literals can be pickled."""
    a = constants("a")[0]
    p = Predicate("p", a)
    problem = Problem(
        "problem_with_timed_initial_literals",
        domain_name="test-domain",
        objects=[a],
        init={p, TimedInitialLiteral(5, Not(p))},
        goal=p,
    )
    assert pickle.loads(pickle.dumps(problem)) == problem  # nosec


def _make_object_fluent_domain(requirements: str) -> Domain:
    """Build a small domain with one object/numeric fluent."""
    return DomainParser()(f"""
    (define (domain test-domain)
        (:requirements {requirements})
        (:types t)
        (:constants c - t)
        (:predicates (p ?x - t))
        (:functions (loc) - t)
    )
    """)


def test_build_goal_object_equality_requires_equality() -> None:
    """Test that a programmatic object equality in a goal requires :equality."""
    domain = _make_object_fluent_domain(":typing :object-fluents")

    problem = Problem(
        name="p",
        domain_name=domain.name,
        goal=EqualTo(
            ObjectFunction("loc", type_tags={"t"}),
            Constant("c", type_tag="t"),
        ),
    )

    with pytest.raises(
        PDDLValidationError,
        match="equality requirement is not specified, but equality is used.",
    ):
        problem.check(domain)


def test_build_init_object_equality_does_not_require_equality() -> None:
    """Test that programmatic object equality in :init is enabled by :object-fluents."""
    domain = _make_object_fluent_domain(":typing :object-fluents")

    # should pass since :init object functions do not require :equality
    # but has to declare :object-functions in domain
    problem = Problem(
        name="p",
        domain_name=domain.name,
        init=[
            EqualTo(
                ObjectFunction("loc", type_tags={"t"}),
                Constant("c", type_tag="t"),
            )
        ],
        goal=And(),
    )

    problem.check(domain)


def test_build_metric_rejects_object_function() -> None:
    """Test that a programmatic metric cannot use an object fluent."""
    domain = _make_object_fluent_domain(":typing :object-fluents")

    # Should fail since we are inserting an object function in metric
    problem = Problem(
        name="p",
        domain_name=domain.name,
        goal=And(),
        metric=Metric(
            ObjectFunction("loc", type_tags={"t"})  # type: ignore[arg-type]
        ),
    )

    with pytest.raises(
        PDDLValidationError,
        match="object fluent cannot be used in a metric expression.",
    ):
        problem.check(domain)


def test_build_metric_rejects_nested_object_function() -> None:
    """Test that a programmatic metric rejects object fluents nested in arithmetic."""
    domain = _make_object_fluent_domain(":typing :object-fluents")

    problem = Problem(
        name="p",
        domain_name=domain.name,
        goal=And(),
        metric=Metric(
            Plus(
                ObjectFunction("loc", type_tags={"t"}),  # type: ignore[arg-type]
                NumericValue(1),
            )
        ),
    )

    with pytest.raises(
        PDDLValidationError,
        match="object fluent cannot be used in a metric expression.",
    ):
        problem.check(domain)


def test_build_numeric_equality_rejects_object_function() -> None:
    """Test that a programmatic numeric equality cannot contain an object fluent."""
    domain = _make_object_fluent_domain(":typing :object-fluents :numeric-fluents")
    # (= (loc) 1) should fail since loc is an object function
    problem = Problem(
        name="p",
        domain_name=domain.name,
        init=[
            FunctionEqualTo(
                ObjectFunction("loc", type_tags={"t"}),  # type: ignore[arg-type]
                NumericValue(1),
            )
        ],
        goal=And(),
    )

    with pytest.raises(
        PDDLValidationError, match="object term cannot be used in a numeric expression."
    ):
        problem.check(domain)

    domain = _make_object_fluent_domain(":typing :object-fluents :numeric-fluents")
    # (= (loc) c) should fail since `c` is a Constant
    problem = Problem(
        name="p",
        domain_name=domain.name,
        init=[
            FunctionEqualTo(
                NumericFunction("loc"),
                Constant("c", type_tag="t"),  # type: ignore[arg-type]
            )
        ],
        goal=And(),
    )

    with pytest.raises(
        PDDLValidationError,
        match="object term cannot be used in a numeric expression.",
    ):
        problem.check(domain)


def test_build_object_assignment_rejects_numeric_value() -> None:
    """Test that a programmatic object assignment cannot use a numeric value."""
    domain = _make_object_fluent_domain(":typing :object-fluents")

    # (assign (loc) 1) should fail since assign is assigned to LHS object function
    problem = Problem(
        name="p",
        domain_name=domain.name,
        init=[
            ObjectAssign(
                ObjectFunction("loc", type_tags={"t"}),
                NumericValue(1),  # type: ignore[arg-type]
            )
        ],
        goal=And(),
    )

    with pytest.raises(
        PDDLValidationError,
        match="numeric expression cannot be used as an object value.",
    ):
        problem.check(domain)
