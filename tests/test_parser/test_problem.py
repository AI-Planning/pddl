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

"""This module contains the tests for the domain parser."""

from textwrap import dedent

import pytest
from lark import ParseError

from pddl.core import Domain
from pddl.exceptions import PDDLParsingError, PDDLValidationError
from pddl.logic import Predicate
from pddl.logic.base import And, Not
from pddl.logic.functions import (
    EqualTo,
    GreaterEqualThan,
    GreaterThan,
    Minus,
    NumericFunction,
    NumericValue,
    Plus,
    UnaryMinus,
)
from pddl.logic.predicates import EqualTo as ObjectEqualTo
from pddl.logic.temporal import TimedInitialLiteral
from pddl.logic.terms import Constant
from pddl.parser.domain import DomainParser
from pddl.parser.problem import ProblemParser
from pddl.requirements import Requirements


def test_problem_requirements_section_parsed() -> None:
    """Check that the requirements section is parsed correctly."""
    problem_str = dedent("""
        (define (problem test-problem)
            (:domain test-domain)
            (:requirements :typing)
            (:objects a b c)
            (:init (p b b b))
            (:goal (g a a a))
        )""")
    problem = ProblemParser()(problem_str)

    assert problem.requirements == {Requirements.TYPING}


def test_problem_objects_repetition_in_simple_typed_lists_not_allowed() -> None:
    """Check objects repetition in simple typed lists is detected and a parsing error is raised."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :typing)
        (:objects a b c a)
        (:init )
        (:goal (and ))
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=".*error while parsing tokens \\['a', 'b', 'c', 'a'\\]: "
        "duplicate name 'a' in typed list already present",
    ):
        ProblemParser()(problem_str)


def test_problem_objects_repetition_in_typed_lists_not_allowed() -> None:
    """Check objects repetition in typed lists is detected and a parsing error is raised."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :typing)
        (:objects a - t1 b - t2 c - t3 a - t4)
        (:init )
        (:goal (and ))
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=r".*error while parsing tokens \['a', '-', 't1', 'b', '-', 't2', 'c', '-', 't3', 'a', '-', 't4'\]: "
        r"duplicate name 'a' in typed list already inherits from types \['t1'\]",
    ):
        ProblemParser()(problem_str)


def test_problem_init_predicate_arg_repetition_allowed() -> None:
    """Check argument repetition in predicate list is allowed."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :typing)
        (:objects a)
        (:init (p a a))
        (:goal (and ))
    )
    """)
    ProblemParser()(problem_str)


def test_problem_init_predicate_repetition_name_allowed() -> None:
    """Check predicate repetition in init condition is allowed."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :typing)
        (:objects a)
        (:init (p a a) (p a a))
        (:goal (and ))
    )
    """)
    ProblemParser()(problem_str)


def test_numeric_comparison_in_goal() -> None:
    """Try to parse a goal with a numeric condition."""
    problem_str = dedent("""
    (define (problem hello-3-times)
        (:domain hello-world-functions)

        (:init
            ; if this was undefined, some planners would not assumed `0`
            (= (hello_counter jimmy) 0)
        )

        (:goal
            (> 5 3)
        )
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.init == {
        EqualTo(NumericFunction("hello_counter", Constant("jimmy")), NumericValue(0))
    }
    assert problem.goal == GreaterThan(NumericValue(5), NumericValue(3))


def test_numeric_function_comparison_in_goal() -> None:
    """Try to parse a goal with a numeric condition and function."""
    problem_str = dedent("""
    (define (problem hello-3-times)
        (:domain hello-world-functions)

        (:init
            ; if this was undefined, some planners would not assumed `0`
            (= (hello_counter jimmy) 0)
        )

        (:goal
            (>= (hello_counter jimmy) 3)
        )
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.init == {
        EqualTo(NumericFunction("hello_counter", Constant("jimmy")), NumericValue(0))
    }
    assert problem.goal == GreaterEqualThan(
        NumericFunction("hello_counter", Constant("jimmy")), NumericValue(3)
    )


def test_numeric_function_equality_in_goal() -> None:
    """Try to parse a goal with a numeric condition and function."""
    problem_str = dedent("""
    (define (problem hello-3-times)
        (:domain hello-world-functions)

        (:init
            ; if this was undefined, some planners would not assumed `0`
            (= (hello_counter jimmy) 0)
            (= (hello_counter jammy) 0)
        )

        (:goal
            (and
                (= 3 (hello_counter jimmy))
                (= (hello_counter jammy) 5)
            )
        )
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.init == {
        EqualTo(NumericFunction("hello_counter", Constant("jimmy")), NumericValue(0)),
        EqualTo(NumericFunction("hello_counter", Constant("jammy")), NumericValue(0)),
    }
    assert problem.goal == And(
        EqualTo(NumericValue(3), NumericFunction("hello_counter", Constant("jimmy"))),
        EqualTo(NumericFunction("hello_counter", Constant("jammy")), NumericValue(5)),
    )


def test_metric_unary_minus() -> None:
    """Check parsing of a metric with unary minus."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :numeric-fluents)
        (:init (= (f) 0))
        (:goal (>= (f) 0))
        (:metric minimize (- (f)))
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.metric is not None
    expression = problem.metric.expression
    assert isinstance(expression, UnaryMinus)
    assert isinstance(expression.operand, NumericFunction)


def test_metric_binary_minus() -> None:
    """Check parsing of a metric with binary minus."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :numeric-fluents)
        (:init (= (f) 0))
        (:goal (>= (f) 0))
        (:metric minimize (- (f) 2))
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.metric is not None
    expression = problem.metric.expression
    assert isinstance(expression, Minus)
    assert len(expression.operands) == 2
    assert isinstance(expression.operands[0], NumericFunction)
    assert isinstance(expression.operands[1], NumericValue)


def test_metric_nested_minus() -> None:
    """Check that a nested binary minus metric keeps its structure."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :numeric-fluents)
        (:init (= (f) 0))
        (:goal (>= (f) 0))
        (:metric minimize (- (f) (- (f) 2)))
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.metric is not None
    expression = problem.metric.expression
    assert isinstance(expression, Minus)
    assert isinstance(expression.operands[0], NumericFunction)
    assert isinstance(expression.operands[1], Minus)
    assert isinstance(expression.operands[1].operands[0], NumericFunction)
    assert isinstance(expression.operands[1].operands[1], NumericValue)
    assert str(expression) == "(- (f) (- (f) 2))"


def test_metric_with_three_operands_not_allowed() -> None:
    """Check that a minus expression with more than two operands is rejected."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :numeric-fluents)
        (:init (= (f) 0))
        (:goal (>= (f) 0))
        (:metric minimize (- (f) 2 3))
    )
    """)

    with pytest.raises(ParseError, match=r"Expected one of:\s*\*\s*RPAR"):
        ProblemParser()(problem_str)


def test_mixed_case_identifiers_across_domain_and_problem() -> None:
    """Test that identifiers are case-insensitive across domain and problem."""
    domain = DomainParser()(
        dedent("""
    (define (domain test-domain)
        (:requirements :strips :typing)
        (:types Counter - object)
        (:predicates (Move ?x - Counter))
        (:action move
            :parameters (?x - Counter)
            :precondition (Move ?x)
            :effect (Move ?x)
        )
    )
    """)
    )
    problem = ProblemParser()(
        dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects c1 - counter)
        (:init (Move c1))
        (:goal (Move c1))
    )
    """)
    )
    problem.check(domain)


def test_parse_timed_initial_literal() -> None:
    """Test parsing of timed initial literals."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects a)
        (:init (p a) (at 5 (q a)) (at 2.5 (not (r a))))
        (:goal (p a)))
    """)
    problem = ProblemParser()(problem_str)
    assert TimedInitialLiteral(5, Predicate("q", Constant("a"))) in problem.init
    assert TimedInitialLiteral(2.5, Not(Predicate("r", Constant("a")))) in problem.init
    assert Predicate("p", Constant("a")) in problem.init


def test_parse_timed_initial_literal_at_predicate_regression() -> None:
    """Test that a normal 'at' predicate in init is not parsed as timed literal."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects truck loc)
        (:init (at truck loc))
        (:goal (at truck loc)))
    """)
    problem = ProblemParser()(problem_str)
    assert problem.init == {Predicate("at", Constant("truck"), Constant("loc"))}


def test_problem_check_timed_initial_literals_requirement() -> None:
    """Test that timed initial literals require :timed-initial-literals."""
    domain = Domain("test-domain", requirements={Requirements.STRIPS})
    problem = ProblemParser()(
        dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects a)
        (:init (at 5 (p a)))
        (:goal (p a)))
    """)
    )
    with pytest.raises(
        PDDLValidationError,
        match="timed-initial-literals requirement is not specified",
    ):
        problem.check(domain)


def test_problem_check_timed_initial_literals_requirement_satisfied() -> None:
    """Test that timed initial literals pass when the requirement is declared."""
    domain = Domain(
        "test-domain",
        requirements={Requirements.STRIPS, Requirements.TIMED_INITIAL_LITERALS},
    )
    problem = ProblemParser()(
        dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects a)
        (:init (at 5 (p a)))
        (:goal (p a)))
    """)
    )
    problem.check(domain)


def test_timed_initial_literal_round_trip() -> None:
    """Test round-trip of a problem with timed initial literals."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects a)
        (:init (p a) (at 5 (q a)) (at 2.5 (not (r a))))
        (:goal (p a)))
    """)
    problem = ProblemParser()(problem_str)
    assert ProblemParser()(str(problem)) == problem


def test_parse_invalid_init_element() -> None:
    """Test that an init element that is neither an assignment / timed literal is rejected."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:objects a)
        (:init (foo 5 (p a)))
        (:goal (p a)))
    """)
    with pytest.raises(ParseError):
        ProblemParser()(problem_str)


def test_parse_object_fluent_initialization() -> None:
    """Parse object-valued initialization."""
    problem_str = dedent("""
    (define (problem test-problem)
        (:domain test-domain)
        (:requirements :typing :fluents)
        (:objects p - package l - location)
        (:init (= (location-of p) l))
        (:goal (at p l)))
    """)
    problem = ProblemParser()(problem_str)
    assert str(problem).count("(= (location-of p) l)") == 1


def test_problem_numeric_equality_uses_domain_context() -> None:
    """With a domain, (= (a o) (b o)) must become numeric comparison."""
    domain = DomainParser()(
        dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (a ?x - t) (b ?x - t))
    )
    """)
    )
    problem = ProblemParser(domain=domain)(
        dedent("""
    (define (problem p)
        (:domain test)
        (:objects o - t)
        (:init (= (a o) 0) (= (b o) 0))
        (:goal (= (a o) (b o))))
    """)
    )
    assert isinstance(problem.goal, EqualTo)


def test_problem_object_equality_uses_domain_context() -> None:
    """With a domain, object-fluent equality stays object equality."""
    domain = DomainParser()(
        dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :equality)
        (:types t loc)
        (:predicates (p ?x - t))
        (:functions (loc-of ?x - t) - loc)
    )
    """)
    )
    problem = ProblemParser(domain)(
        dedent("""
    (define (problem p)
        (:domain test)
        (:objects o - t l - loc)
        (:init (= (loc-of o) l))
        (:goal (= (loc-of o) l)))
    """)
    )
    assert isinstance(problem.goal, ObjectEqualTo)


def test_equality_numeric_expression_in_goal() -> None:
    """Test that an arithmetic expression on the left of numeric equality is parsed."""
    problem_str = dedent("""
    (define (problem p)
        (:domain test)
        (:init (= (f) 0))
        (:goal (= (+ (f) 1) 2))
    )
    """)
    problem = ProblemParser()(problem_str)
    assert problem.goal == EqualTo(
        Plus(NumericFunction("f"), NumericValue(1)), NumericValue(2)
    )


def test_problem_with_domain_action_costs_total_cost_init():
    """Test that problem parses `total-cost` with :action-costs req."""
    domain = DomainParser()("""
    (define (domain d)
        (:requirements :action-costs)
        (:functions (total-cost))
    )
    """)
    problem = ProblemParser(domain=domain)("""
    (define (problem p)
        (:domain d)
        (:init (= (total-cost) 0))
        (:goal (and))
        (:metric minimize (total-cost))
    )
    """)
    assert problem.init


def test_problem_parser_does_not_leak_objects_between_problems() -> None:
    """Test that a reused parser does not resolve objects from a previous problem."""
    domain = DomainParser()(
        dedent("""
        (define (domain test-domain)
            (:requirements :typing :object-fluents)
            (:types t)
            (:constants c - t)
            (:predicates (p ?x - t))
            (:functions (loc) - t))
        """)
    )
    parser = ProblemParser(domain=domain)

    parser(
        dedent("""
        (define (problem p1)
            (:domain test-domain)
            (:objects box1 - t)
            (:init (= (loc) box1))
            (:goal (p box1)))
        """)
    )

    with pytest.raises(
        PDDLParsingError,
        match="Name 'box1' is neither a constant nor an object function.",
    ):
        parser(
            dedent("""
            (define (problem p2)
                (:domain test-domain)
                (:init (= (loc) box1))
                (:goal (p box1)))
            """)
        )


def test_problem_parser_does_not_leak_type_tags_between_problems() -> None:
    """Test that a reused standalone parser does not leak object type tags."""
    parser = ProblemParser()

    parser(
        dedent("""
        (define (problem p1)
            (:domain d)
            (:objects box1 - t)
            (:init (= (loc) box1))
            (:goal (and)))
        """)
    )

    problem = parser(
        dedent("""
        (define (problem p2)
            (:domain d)
            (:init (= (loc) box1))
            (:goal (and)))
        """)
    )

    init_el = next(iter(problem.init))
    assert isinstance(init_el, ObjectEqualTo)
    assert init_el.right.type_tags == frozenset()


def test_parse_init_object_equality_without_equality() -> None:
    """Test that :init object equality does not require :equality."""
    domain = DomainParser()("""
        (define (domain test-domain)
            (:requirements :typing :object-fluents)
            (:types t)
            (:constants c - t)
            (:functions (loc) - t)
        )
    """)

    problem = ProblemParser(domain=domain)("""
        (define (problem p)
            (:domain test-domain)
            (:init (= (loc) c))
            (:goal (and))
        )
    """)

    assert isinstance(next(iter(problem.init)), ObjectEqualTo)
