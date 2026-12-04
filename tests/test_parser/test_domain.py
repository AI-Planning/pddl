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
from typing import cast

import pytest
from lark import ParseError

from pddl.custom_types import name
from pddl.durative_action import DurativeAction
from pddl.exceptions import (
    PDDLMissingRequirementError,
    PDDLParsingError,
    PDDLValidationError,
)
from pddl.logic.base import And, ExistsCondition, ForallCondition, Not
from pddl.logic.effects import Forall, When
from pddl.logic.functions import (
    Assign,
    BinaryFunction,
    Divide,
    DurationVariable,
    GreaterEqualThan,
    GreaterThan,
    Increase,
    Minus,
    NumericFunction,
    NumericValue,
    ObjectAssign,
    ObjectFunction,
    UnaryMinus,
    Undefined,
)
from pddl.logic.functions import EqualTo as FunctionEqualTo
from pddl.logic.predicates import EqualTo, Predicate
from pddl.logic.temporal import (
    Duration,
    SimpleDurationConstraint,
    TimedCondition,
    TimedEffect,
    TimeSpecifier,
)
from pddl.logic.terms import Constant, Variable
from pddl.parser.domain import DomainParser, DomainTransformer
from pddl.parser.symbols import Symbols
from pddl.requirements import Requirements
from tests.conftest import TEXT_SYMBOLS


def test_hierarchical_types() -> None:
    """Test correct parsing of hierarchical types (see https://github.com/AI-Planning/pddl/issues/70)."""
    domain_str = dedent("""
    (define (domain logistics)
        (:requirements :strips :typing)
        (:types truck airplane - vehicle
            package vehicle - physobj
            airport location - place
            city place physobj - object)
        (:predicates (in-city ?loc - place ?city - city)
            (at ?obj - physobj ?loc - place)
            (in ?pkg - package ?veh - vehicle))
        (:action LOAD-TRUCK
            :parameters   (?pkg - package ?truck - truck ?loc - place)
            :precondition (and (at ?truck ?loc) (at ?pkg ?loc))
            :effect       (and (not (at ?pkg ?loc)) (in ?pkg ?truck)))
    )
    """)
    domain = DomainParser()(domain_str)

    assert domain.types == {
        "truck": "vehicle",
        "airplane": "vehicle",
        "package": "physobj",
        "vehicle": "physobj",
        "airport": "place",
        "location": "place",
        "city": None,
        "place": None,
        "physobj": None,
    }


def test_hierarchical_types_2() -> None:
    """Test correct parsing of hierarchical types, Storage domain."""
    domain_str = dedent("""
    (define (domain logistics)
        (:requirements :strips :typing)
        (:types hoist surface place area - object
            container depot - place
            storearea transitarea - area
            crate - surface)
    )
    """)
    domain = DomainParser()(domain_str)
    assert domain.types == {
        "hoist": None,
        "surface": None,
        "place": None,
        "area": None,
        "container": "place",
        "depot": "place",
        "storearea": "area",
        "transitarea": "area",
        "crate": "surface",
    }


def test_types_repetition_in_simple_typed_lists_not_allowed() -> None:
    """Check types repetition in simple typed lists is detected and a parsing error is raised."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types a b c a)
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=r".*error while parsing tokens \['a', 'b', 'c', 'a'\]: "
        "duplicate name 'a' in typed list already present",
    ):
        DomainParser()(domain_str)


def test_types_repetition_in_typed_lists_not_allowed() -> None:
    """Check types repetition in typed lists is detected and a parsing error is raised."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types a - t1 b c - t2 a - t3)
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=r".*error while parsing tokens \['a', '-', 't1', 'b', 'c', '-', 't2', 'a', '-', 't3'\]: "
        r"duplicate name 'a' in typed list already inherits from types \['t1'\]",
    ):
        DomainParser()(domain_str)


def test_typing_requirement_under_other_domain_requirements() -> None:
    """Check :typing requirement does not throw error if other domain requirements that includes it are detected."""
    domain_str = dedent("""
(define (domain test)
  (:requirements :adl)
  (:types a b c)
  (:predicates
    (predicate1 ?x - a)
    (predicate2 ?x - b)
    (predicate3 ?x - c)
    )
  )
    """)

    domain = DomainParser()(domain_str)
    assert domain.types == {
        "a": None,
        "b": None,
        "c": None,
    }


@pytest.mark.parametrize("keyword", TEXT_SYMBOLS - {Symbols.OBJECT.value})
def test_keyword_usage_not_allowed_as_name(keyword) -> None:
    """Check keywords usage as names is detected and a parsing error is raised."""
    domain_str = dedent(f"""
    (define (domain test)
        (:requirements :typing)
        (:types {keyword})
    )
    """)

    with pytest.raises(
        PDDLValidationError,
        match=f".*invalid name '{keyword}': it is a keyword",
    ):
        DomainParser()(domain_str)


@pytest.mark.parametrize("keyword", TEXT_SYMBOLS - {Symbols.OBJECT.value})
def test_keyword_usage_not_allowed_as_type(keyword) -> None:
    """Check keywords usage as types is detected and a parsing error is raised."""
    domain_str = dedent(f"""
    (define (domain test)
        (:requirements :typing)
        (:types t1 - {keyword})
    )
    """)

    with pytest.raises(
        PDDLValidationError,
        match=f".*invalid type '{keyword}': it is a keyword",
    ):
        DomainParser()(domain_str)


def test_constants_repetition_in_simple_typed_lists_not_allowed() -> None:
    """Check constants repetition in simple typed lists is detected and a parsing error is raised."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types t1)
        (:constants c1 c2 c3 c1)
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=".*error while parsing tokens \\['c1', 'c2', 'c3', 'c1'\\]: "
        "duplicate name 'c1' in typed list already present",
    ):
        DomainParser()(domain_str)


def test_constants_repetition_in_typed_lists_not_allowed() -> None:
    """Check constants repetition in typed lists is detected and a parsing error is raised."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types t1 t2)
        (:constants c1 - t1 c1 - t2)
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=".*error while parsing tokens \\['c1', '-', 't1', 'c1', '-', 't2'\\]: "
        "duplicate name 'c1' in typed list already inherits from types \\['t1'\\]",
    ):
        DomainParser()(domain_str)


def test_variables_repetition_in_simple_typed_lists_allowed() -> None:
    """Check variables repetition in simple typed lists is allowed."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:predicates (p ?x ?y ?z ?x))
    )
    """)

    DomainParser()(domain_str)


def test_variables_repetition_in_typed_lists_not_allowed() -> None:
    """Check variables repetition in typed lists is detected and a parsing error is raised."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types t1 t2)
        (:predicates (p ?x - (either t1 t2) ?x - t3))
    )
    """)

    with pytest.raises(
        PDDLParsingError,
        match=r".*error while parsing tokens \['x', '-', \['t1', 't2'\], 'x', '-', \['t3'\]\]: "
        r"invalid types for item \'x\': previous known tags were \['t1', 't2'\], got \['t3'\]",
    ):
        DomainParser()(domain_str)


def test_variables_typed_with_not_available_types() -> None:
    """Check variables with non-available types raises a parsing error."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types t1)
        (:predicates (p ?x - t2))
    )
    """)

    with pytest.raises(
        PDDLValidationError,
        match=r"types \['t2'\] of term Variable\(x\) are not in available types \{'t1'\}",
    ):
        DomainParser()(domain_str)


def test_variables_repetition_allowed_if_same_type() -> None:
    """Check variables repetition in typed lists is allowed."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing :existential-preconditions :universal-preconditions)
        (:types t1 t2)
        (:predicates (p ?x - (either t1 t2) ?x - (either t1 t2)))
        (:action a
            :parameters (?x - t1 ?x - t1)
            :precondition (and (exists (?x - t1) (p ?x ?x)) (forall (?x - t1) (p ?x ?x)))
            :effect (p ?x ?x)
        )
    )
    """)
    DomainParser()(domain_str)


def test_action_parameter_type_propagation_in_precondition_and_effect() -> None:
    """Test that the type tags of vars in single action parameters propagate correctly in precondition/effect terms."""
    # single param ?v - mytype; ensure propagation to precondition and effect
    domain_str = dedent("""
    (define (domain action_type_propagation)
        (:requirements :typing)
        (:types mytype - object)
        (:predicates
           (P ?x - mytype)
           (Q ?x)                ; untyped here on purpose
        )
        (:action use_v
          :parameters (?v - mytype)
          :precondition (Q ?v)
          :effect (P ?v))
    )
    """)
    domain = DomainParser()(domain_str)

    action = next(iter(domain.actions))
    assert action.name == "use_v"

    param_v = action.parameters[0]
    assert param_v.type_tags == {"mytype"}

    assert type(action.precondition) is Predicate
    v_in_pre = action.precondition.terms[0]

    assert type(action.effect) is Predicate
    v_in_eff = action.effect.terms[0]

    # type should be propagated to both occurrences within the action's scope
    assert v_in_pre.type_tags == {"mytype"}
    assert v_in_eff.type_tags == {"mytype"}

    # and the variables should be "the same variable" within the same scope
    assert param_v == v_in_pre
    assert param_v == v_in_eff
    assert v_in_pre == v_in_eff


def test_action_multiple_parameters_each_propagates_independently() -> None:
    """Test that the type tags of vars in many actions parameters propagate correctly in precondition/effect terms."""
    # two params ?x - mytype1 and ?y - mytype2; ensure each keeps its own types
    domain_str = dedent("""
    (define (domain action_two_params)
        (:requirements :typing)
        (:types mytype1 mytype2)
        (:predicates
           (R ?x - mytype1 ?y - mytype2)
           (Q ?x)  ; untyped, to check propagation from parameters
           (S ?y)  ; untyped, to check propagation from parameters
        )
        (:action use_xy
          :parameters (?x - mytype1 ?y - mytype2)
          :precondition (Q ?x)
          :effect (R ?x ?y))
        (:action use_yx
          :parameters (?x - mytype1 ?y - mytype2)
          :precondition (S ?y)
          :effect (R ?x ?y))
    )
    """)
    domain = DomainParser()(domain_str)

    # ---- Check variable types in predicate *definitions* ----
    preds = {p.name: p for p in domain.predicates}
    pred_R = preds[name("R")]
    pred_Q = preds[name("Q")]
    pred_S = preds[name("S")]

    x_in_R_def = pred_R.terms[0]
    y_in_R_def = pred_R.terms[1]
    assert x_in_R_def.type_tags == {"mytype1"}
    assert y_in_R_def.type_tags == {"mytype2"}

    x_in_Q_def = pred_Q.terms[0]
    y_in_S_def = pred_S.terms[0]
    assert x_in_Q_def.type_tags == set()
    assert y_in_S_def.type_tags == set()
    # ---------------------------------------------------------

    # Sort for deterministic order
    actions = sorted(domain.actions, key=lambda a: a.name)
    action1 = actions[0]  # use_xy
    action2 = actions[1]  # use_yx
    assert action1.name == "use_xy"
    assert action2.name == "use_yx"

    # ---------- Action 1: use_xy ----------
    x_param1, y_param1 = action1.parameters
    assert x_param1.type_tags == {"mytype1"}
    assert y_param1.type_tags == {"mytype2"}

    # Precondition uses only ?x
    assert type(action1.precondition) is Predicate
    x_in_pre1 = action1.precondition.terms[0]
    assert x_in_pre1.type_tags == {"mytype1"}
    assert x_in_pre1 == x_param1

    # Effect uses both ?x and ?y, in order
    assert type(action1.effect) is Predicate
    x_in_eff1 = action1.effect.terms[0]
    y_in_eff1 = action1.effect.terms[1]
    assert x_in_eff1.type_tags == {"mytype1"}
    assert y_in_eff1.type_tags == {"mytype2"}

    # Identity preserved per variable
    assert x_in_eff1 == x_param1
    assert y_in_eff1 == y_param1
    assert x_in_eff1 != y_in_eff1

    # ---------- Action 2: use_yx ----------
    x_param2, y_param2 = action2.parameters
    assert x_param2.type_tags == {"mytype1"}
    assert y_param2.type_tags == {"mytype2"}

    # Precondition uses only ?y
    assert type(action2.precondition) is Predicate
    y_in_pre2 = action2.precondition.terms[0]
    assert y_in_pre2.type_tags == {"mytype2"}
    assert y_in_pre2 == y_param2

    # Effect uses both ?x and ?y, in order
    assert type(action2.effect) is Predicate
    x_in_eff2 = action2.effect.terms[0]
    y_in_eff2 = action2.effect.terms[1]
    assert x_in_eff2.type_tags == {"mytype1"}
    assert y_in_eff2.type_tags == {"mytype2"}

    # Identity preserved per variable
    assert x_in_eff2 == x_param2
    assert y_in_eff2 == y_param2
    assert x_in_eff2 != y_in_eff2


def test_variables_types_propagated_in_derived_predicate() -> None:
    """Test that variables occurring in definition of derived predicate propagated in its condition."""
    domain_str = dedent("""
    (define (domain samevariabledifferent)
        (:requirements :typing)
        (:types mytype)
        (:predicates
           (P ?v - mytype)
           (Q ?v)
        )
        (:derived (P ?v)
          (Q ?v))
        )
    """)
    domain = DomainParser()(domain_str)

    # check that type of variable ?v in predicates is parsed correctly
    _predicates_sorted_by_name = sorted(domain.predicates, key=lambda p: p.name)
    predicate_p = _predicates_sorted_by_name[0]
    predicate_q = _predicates_sorted_by_name[1]
    var_v_in_pred_p = predicate_p.terms[0]
    var_v_in_pred_q = predicate_q.terms[0]
    assert var_v_in_pred_p.type_tags == {"mytype"}
    assert var_v_in_pred_q.type_tags == set()
    assert var_v_in_pred_p != var_v_in_pred_q

    # check that type of variable ?v in derived predicate is propagated even if type does not occur
    axiom = next(iter(domain.derived_predicates))
    assert type(axiom.predicate) is Predicate
    var1 = axiom.predicate.terms[0]
    assert type(axiom.condition) is Predicate
    var2 = axiom.condition.terms[0]
    assert var1.type_tags == var2.type_tags == {"mytype"}
    assert var1 == var2


def test_variables_types_propagated_in_derived_predicate_complex_condition() -> None:
    """Test that variables occurring in definition of derived predicate propagated in its complex condition."""
    domain_str = dedent("""
    (define (domain samevariabledifferent)
        (:requirements :typing :equality :quantified-preconditions :numeric-fluents)
        (:types mytype mytype2 mytype3)
        (:predicates
           (P ?v - mytype)
           (Q ?v)
           (R ?v)
        )
        (:derived (P ?v)
          (and
            (Q ?v)
            (not (R ?v))
            (exists (?v - mytype2) (Q ?v))
            (forall (?v - mytype3) (Q ?v))
            (= ?v ?v)
            (>= 1 0)
          )
        )
    )
    """)
    domain = DomainParser()(domain_str)

    # check that type of variable ?v in predicates is parsed correctly
    mytype = "mytype"
    mytype2 = "mytype2"
    mytype3 = "mytype3"
    _predicates_sorted_by_name = sorted(domain.predicates, key=lambda p: p.name)
    predicate_p = _predicates_sorted_by_name[0]
    predicate_q = _predicates_sorted_by_name[1]
    predicate_r = _predicates_sorted_by_name[2]
    var_v_in_pred_p = predicate_p.terms[0]
    var_v_in_pred_q = predicate_q.terms[0]
    var_v_in_pred_r = predicate_r.terms[0]
    assert var_v_in_pred_p.type_tags == {mytype}
    assert var_v_in_pred_q.type_tags == set()
    assert var_v_in_pred_r.type_tags == set()
    assert var_v_in_pred_p != var_v_in_pred_q

    # check that type of variable ?v in derived predicate is propagated even if type does not occur
    axiom = next(iter(domain.derived_predicates))
    assert type(axiom.predicate) is Predicate
    var1 = axiom.predicate.terms[0]

    assert type(axiom.condition) is And
    operands = axiom.condition.operands
    pred_q, not_pred_r, exists_pred_v2, forall_pred_v3, eq_v_v, ge_pred_1_0 = operands

    assert type(pred_q) is Predicate
    q_var = pred_q.terms[0]
    assert q_var.type_tags == {mytype}
    assert var1 == q_var

    assert type(not_pred_r) is Not
    assert type(not_pred_r.argument) is Predicate
    not_var = not_pred_r.argument.terms[0]
    assert not_var.type_tags == {mytype}
    assert var1 == not_var

    assert type(exists_pred_v2) is ExistsCondition
    assert list(exists_pred_v2.variables)[0].type_tags == {mytype2}
    assert type(exists_pred_v2.condition) is Predicate
    exists_var = exists_pred_v2.condition.terms[0]
    assert exists_var.type_tags == {mytype2}
    assert var1 != exists_var

    assert type(forall_pred_v3) is ForallCondition
    assert list(forall_pred_v3.variables)[0].type_tags == {mytype3}
    assert type(forall_pred_v3.condition) is Predicate
    forall_var = forall_pred_v3.condition.terms[0]
    assert forall_var.type_tags == {mytype3}
    assert var1 != forall_var

    assert type(eq_v_v) is EqualTo
    eq_v1 = eq_v_v.left
    eq_v2 = eq_v_v.right
    assert eq_v1.type_tags == {mytype}
    assert var1 == eq_v1
    assert eq_v2.type_tags == {mytype}
    assert var1 == eq_v2

    assert type(ge_pred_1_0) is GreaterEqualThan


def test_variables_types_propagated_in_derived_predicate_complex_hierarchy() -> None:
    """Test that variables occurring in definition of derived predicate propagated in its condition."""
    domain_str = dedent("""
    (define (domain samevariabledifferent)
        (:requirements :typing)
        (:types child1 - root_type
                child2 - child1
                child3 - root_type)
        (:predicates
           (P ?v - root_type)
           (Q ?v)
           (R ?v)
        )
        (:derived (P ?v - child1) (Q ?v))
        (:derived (P ?v - child3) (R ?v))
    )
    """)
    domain = DomainParser()(domain_str)
    axioms = sorted(
        domain.derived_predicates, key=lambda dp: cast(Predicate, dp.condition).name
    )
    axiom_pq = axioms[0]
    axiom_pr = axioms[1]

    assert axiom_pq.predicate.terms[0].type_tags == {"child1"}
    assert cast(Predicate, axiom_pq.condition).terms[0].type_tags == {"child1"}

    assert axiom_pr.predicate.terms[0].type_tags == {"child3"}
    assert cast(Predicate, axiom_pr.condition).terms[0].type_tags == {"child3"}


def test_check_action_costs_requirement_with_total_cost() -> None:
    """Check action costs requirement when total-cost is specified."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types t1 t2)
        (:predicates (p ?x - t1 ?y - t2))
        (:functions (total-cost))
        (:action a
            :parameters (?x - t1 ?y - t2)
            :precondition (and (p ?x ?x))
            :effect (and (p ?x ?x) (increase (total-cost) 1))
        )
    )
    """)
    with pytest.raises(
        PDDLValidationError,
        match=r"action costs requirement is not specified, but the total-cost function is specified.",
    ):
        DomainParser()(domain_str)


def test_variable_types_in_strips_action_definition() -> None:
    """Check typing for predicate variables in action preconditions and effects."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing)
        (:types t1 t2)
        (:predicates (p ?x - t1 ?y - t2))
        (:action a
            :parameters (?x - t1 ?y - t2)
            :precondition (p ?x ?y)
            :effect (p ?x ?y)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    x = Variable("x", {"t1"})
    y = Variable("y", {"t2"})
    assert action.parameters == (x, y)
    assert isinstance(action.precondition, Predicate)
    assert action.precondition.terms == (x, y)
    assert isinstance(action.effect, Predicate)
    assert action.effect.terms == (x, y)


def test_variable_types_in_numeric_action_definition() -> None:
    """Check typing for function variables in action preconditions and effects."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing :numeric-fluents)
        (:types t1 t2)
        (:functions (f ?x - t1 ?y - t2))
        (:action a
            :parameters (?x - t1 ?y - t2)
            :precondition (<= 1 (f ?x ?y))
            :effect (increase (f ?x ?y) 1)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    x = Variable("x", {"t1"})
    y = Variable("y", {"t2"})
    assert action.parameters == (x, y)
    assert isinstance(action.precondition, BinaryFunction)
    assert isinstance(action.precondition.operands[1], NumericFunction)
    assert action.precondition.operands[1].terms == (x, y)
    assert isinstance(action.effect, Increase)
    assert isinstance(action.effect.operands[0], NumericFunction)
    assert action.effect.operands[0].terms == (x, y)


def test_number_parsing() -> None:
    """Check parsing of numbers in  action preconditions and effects."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing :numeric-fluents)
        (:types t1 t2)
        (:functions (f ?x - t1 ?y - t2) (g ?x - t2))
        (:action a
            :parameters (?x - t1 ?y - t2)
            :precondition (and (<= 10 (f ?x ?y)) (> (g ?y) 2.5))
            :effect (and (decrease (f ?x ?y) 42) (increase (g ?y) 0.5))
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    x = Variable("x", {"t1"})
    y = Variable("y", {"t2"})
    assert action.parameters == (x, y)
    assert isinstance(action.precondition, And)
    f_precond = action.precondition.operands[0]
    assert isinstance(f_precond, BinaryFunction)
    g_precond = action.precondition.operands[1]
    assert isinstance(g_precond, BinaryFunction)
    assert type(f_precond.operands[0]) is NumericValue
    assert type(f_precond.operands[0].value) is int
    assert f_precond.operands[0] == NumericValue(10)
    assert isinstance(f_precond.operands[1], NumericFunction)
    assert f_precond.operands[1].terms == (x, y)
    assert type(g_precond.operands[1]) is NumericValue
    assert type(g_precond.operands[1].value) is float
    assert g_precond.operands[1] == NumericValue(2.5)
    assert isinstance(g_precond.operands[0], NumericFunction)
    assert g_precond.operands[0].terms == (y,)
    assert isinstance(action.effect, And)
    f_effect = action.effect.operands[0]
    assert isinstance(f_effect, BinaryFunction)
    assert isinstance(f_effect.operands[0], NumericFunction)
    assert isinstance(f_effect.operands[1], NumericValue)
    g_effect = action.effect.operands[1]
    assert isinstance(g_effect, BinaryFunction)
    assert isinstance(g_effect.operands[0], NumericFunction)
    assert isinstance(g_effect.operands[1], NumericValue)
    assert f_effect.operands[0].terms == (x, y)
    assert type(f_effect.operands[1]) is NumericValue
    assert type(f_effect.operands[1].value) is int
    assert f_effect.operands[1] == NumericValue(42)
    assert g_effect.operands[0].terms == (y,)
    assert type(g_effect.operands[1]) is NumericValue
    assert type(g_effect.operands[1].value) is float
    assert g_effect.operands[1] == NumericValue(0.5)


def test_unary_minus_in_precondition() -> None:
    """Check parsing of unary minus in a numeric precondition."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (>=0 (- (f)))
            :effect (and (increase (f) 1))
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    precondition = action.precondition
    assert isinstance(precondition, BinaryFunction)
    unary_minus = precondition.operands[1]
    assert isinstance(unary_minus, UnaryMinus)
    assert isinstance(unary_minus.operand, NumericFunction)
    assert str(unary_minus) == f"({Symbols.MINUS.value} (f))"


def test_unary_minus_in_numeric_effect() -> None:
    """Check parsing of unary minus in a numeric effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (>= (f) 0)
            :effect (and (increase (f) (- 1)))
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    effect = action.effect
    assert isinstance(effect, BinaryFunction)  # increase
    unary_minus = effect.operands[1]
    assert isinstance(unary_minus, UnaryMinus)
    assert unary_minus.operand == NumericValue(1)


def test_binary_minus_in_precondition() -> None:
    """Check parsing of binary minus in a numeric precondition."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f) (g))
        (:action a
            :parameters ()
            :precondition (>= 0 (- (f) (g)))
            :effect (and (increase (f) 1))
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    precondition = action.precondition
    assert isinstance(precondition, BinaryFunction)
    binary_minus = precondition.operands[1]
    assert isinstance(binary_minus, Minus)
    assert len(binary_minus.operands) == 2
    assert isinstance(binary_minus.operands[0], NumericFunction)
    assert isinstance(binary_minus.operands[1], NumericFunction)


def test_binary_minus_in_numeric_effect() -> None:
    """Check parsing of binary minus in a numeric effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f) (g))
        (:action a
            :parameters ()
            :precondition (>= (f) 0)
            :effect (and (increase (f) (- (g) 1)))
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    effect = action.effect
    assert isinstance(effect, BinaryFunction)  # increase
    binary_minus = effect.operands[1]
    assert isinstance(binary_minus, Minus)
    assert len(binary_minus.operands) == 2
    assert isinstance(binary_minus.operands[0], NumericFunction)
    assert isinstance(binary_minus.operands[1], NumericValue)


def test_nested_minus_in_precondition_preserved() -> None:
    """Check that a nested binary minus is a precondition keeps its structure."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (= (- (f) (- (f) 2)) 3)
            :effect (and (increase (f) 1))
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    precondition = action.precondition
    assert isinstance(precondition, BinaryFunction)
    exp1 = precondition.operands[0]
    assert str(exp1) == "(- (f) (- (f) 2))"
    assert isinstance(exp1, Minus)
    assert isinstance(exp1.operands[0], NumericFunction)
    assert isinstance(exp1.operands[1], Minus)
    assert isinstance(exp1.operands[1].operands[0], NumericFunction)
    assert isinstance(exp1.operands[1].operands[1], NumericValue)


def test_minus_with_three_operands_not_allowed() -> None:
    """Check that a minus expression with more than two operands is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (>= 0 (- 1 2 3))
            :effect (and (increase (f) 1))
        )
    )
    """)
    with pytest.raises(ParseError, match=r"Expected one of:\s*\*\s*RPAR"):
        DomainParser()(domain_str)


def test_unary_minus_domain_round_trip() -> None:
    """Check that a domain with unary minus round-trips through str()."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (>= 0 (- (f)))
            :effect (and (increase (f) (- 1)))
        )
    )
    """)
    domain = DomainParser()(domain_str)
    assert DomainParser()(str(domain)) == domain


def test_unary_minus_in_derived_predicate_condition() -> None:
    """Check parsing of unary minus in a derived predicate condition."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :numeric-fluents)
        (:predicates (g))
        (:functions (f))
        (:derived (g)
            (>= 0 (- (f)))
        )
    )
    """)
    axiom = next(iter(DomainParser()(domain_str).derived_predicates))
    condition = axiom.condition
    assert isinstance(condition, GreaterEqualThan)
    assert isinstance(condition.operands[1], UnaryMinus)


def test_mixed_case_type_identifiers() -> None:
    """Test that type identifiers are case-insensitive."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types Counter - object)
        (:functions (f))
        (:action a
            :parameters (?c - counter)
            :precondition (and (<= (f) 3))
            :effect (and (increase (f) 1))
        )
    )
    """)
    domain = DomainParser()(domain_str)
    assert name("counter") in domain.types
    assert domain.types[name("counter")] is None


def test_parse_basic_durative_action() -> None:
    """Test parsing of a basic durative action."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions)
        (:types t1)
        (:predicates (p ?x - t1) (q ?x - t1))
        (:durative-action a
            :parameters (?x - t1)
            :duration (= ?duration 5)
            :condition (at start (p ?x))
            :effect (at end (q ?x)))
    )
    """)
    domain = DomainParser()(domain_str)
    assert len(domain.durative_actions) == 1
    action = next(iter(domain.durative_actions))
    x = Variable("x", {"t1"})
    assert isinstance(action, DurativeAction)
    assert action.name == "a"
    assert action.parameters == (x,)
    assert action.duration == Duration(
        SimpleDurationConstraint(Symbols.EQUAL.value, NumericValue(5))
    )
    assert action.condition == TimedCondition(TimeSpecifier.START, Predicate("p", x))
    assert action.effect == TimedEffect(TimeSpecifier.END, Predicate("q", x))


def test_parse_durative_action_over_all() -> None:
    """Test parsing of 'over all' in a durative action condition."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (and (at start (p)) (over all (p)) (at end (p)))
            :effect (at end (p)))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert action.condition == And(
        TimedCondition(TimeSpecifier.START, Predicate("p")),
        TimedCondition(TimeSpecifier.OVER_ALL, Predicate("p")),
        TimedCondition(TimeSpecifier.END, Predicate("p")),
    )


def test_parse_durative_action_duration_inequalities() -> None:
    """Test parsing of a conjunctive duration constraint with inequalities."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :duration-inequalities)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (and (>= ?duration 1) (<= ?duration 10))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert action.duration == Duration(
        SimpleDurationConstraint(Symbols.GREATER_EQUAL.value, NumericValue(1)),
        SimpleDurationConstraint(Symbols.LESSER_EQUAL.value, NumericValue(10)),
    )


def test_parse_durative_action_numeric_effect() -> None:
    """Test parsing of a numeric timed effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :numeric-fluents)
        (:predicates (p))
        (:functions (f))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (and (at end (p)) (at end (increase (f) 1))))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert isinstance(action.effect, And)
    assert {str(e) for e in action.effect.operands} == {
        "(at end (p))",
        "(at end (increase (f) 1))",
    }


def test_durative_action_missing_requirement() -> None:
    """Test that a durative action without the requirement raises an error."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(PDDLMissingRequirementError):
        DomainParser()(domain_str)


def test_duration_inequalities_missing_requirement() -> None:
    """Test that duration inequalities without the requirement raises an error."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (and (>= ?duration 1))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(PDDLMissingRequirementError):
        DomainParser()(domain_str)


def test_durative_action_at_predicate_start_end_constants_regression() -> None:
    """Test that 'at', 'start' and 'end' are not treated as reserved keywords."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions)
        (:types t1)
        (:constants start end)
        (:predicates (at ?t - t1))
        (:action a
            :parameters (?t - t1)
            :precondition (at ?t)
            :effect (at ?t))
        (:durative-action b
            :parameters (?t - t1)
            :duration (= ?duration 1)
            :condition (at start (at ?t))
            :effect (at end (at ?t)))
    )
    """)
    domain = DomainParser()(domain_str)
    assert {c.name for c in domain.constants} == {"start", "end"}
    assert len(domain.actions) == 1
    assert len(domain.durative_actions) == 1


def test_durative_action_round_trip() -> None:
    """Test that a domain with a durative action round-trip through str()."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions :duration-inequalities :numeric-fluents)
        (:types loc)
        (:predicates (at ?l - loc) (visited ?l - loc))
        (:functions (f))
        (:durative-action a
            :parameters (?from - loc ?to - loc)
            :duration (and (>= ?duration 1) (<= ?duration 10))
            :condition (and (at start (at ?from)) (at end (at ?to)))
            :effect (and
                (at start (not (at ?from)))
                (at end (at ?to))
                (at end (visited ?to))
                (at end (increase (f) 1))))
    )
    """)
    domain = DomainParser()(domain_str)
    assert DomainParser()(str(domain)) == domain


def test_parse_bare_top_level_duration_inequality() -> None:
    """Test parsing of a bare top-level duration inequality."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :duration-inequalities)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (>= ?duration 0)
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert action.duration == Duration(
        SimpleDurationConstraint(Symbols.GREATER_EQUAL.value, NumericValue(0))
    )


def test_parse_bare_top_level_duration_less_equal() -> None:
    """Test parsing of a bare top-level '<=' duration constraint."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :duration-inequalities)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (<= ?duration 5)
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert action.duration == Duration(
        SimpleDurationConstraint(Symbols.LESSER_EQUAL.value, NumericValue(5))
    )


def test_top_level_duration_inequality_missing_requirements() -> None:
    """Test that a bare inequality is missing requirement."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (>= ?duration 0)
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(PDDLMissingRequirementError):
        DomainParser()(domain_str)


def test_parse_duration_variable_in_effect() -> None:
    """Test parsing of '?duration' used inside a numeric effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :numeric-fluents)
        (:predicates (p))
        (:functions (total))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (and (at end (p)) (at end (increase (total) ?duration))))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert isinstance(action.effect, And)
    assert any(
        isinstance(e, TimedEffect)
        and isinstance(e.effect, Increase)
        and any(isinstance(op, DurationVariable) for op in e.effect.operands)
        for e in action.effect.operands
    )


def test_parse_duration_variable_in_effect_arithmetic() -> None:
    """Test parsing of '?duration' inside arithmetic in an effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions :numeric-fluents)
        (:types thing)
        (:predicates (p))
        (:functions (total) (rate ?r - thing))
        (:durative-action a
            :parameters (?r - thing)
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (at end (increase (total) (* ?duration (rate ?r)))))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert isinstance(action.effect, TimedEffect)
    assert str(action.effect.effect) == "(increase (total) (* ?duration (rate ?r)))"


def test_parse_durative_action_duration_at_time_specifier() -> None:
    """Test parsing of duration constraints wrapped with 'at start'/'at end'."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :duration-inequalities)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (and (at start (>= ?duration 1)) (at end (<= ?duration 10)))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert action.duration == Duration(
        SimpleDurationConstraint(
            Symbols.GREATER_EQUAL.value,
            NumericValue(1),
            time_specifier=TimeSpecifier.START,
        ),
        SimpleDurationConstraint(
            Symbols.LESSER_EQUAL.value,
            NumericValue(10),
            time_specifier=TimeSpecifier.END,
        ),
    )


def test_parse_bare_duration_at_start() -> None:
    """Test parsing of a bare 'at start' duration constraint."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (at start (= ?duration 5))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert action.duration == Duration(
        SimpleDurationConstraint(
            Symbols.EQUAL.value, NumericValue(5), time_specifier=TimeSpecifier.START
        )
    )


def test_parse_duration_at_time_specifier_round_trip() -> None:
    """Test round-trip of a domain with 'at start'/'at end' duration constraints."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :duration-inequalities)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (and (at start (>= ?duration 1)) (at end (<= ?duration 10)))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    domain = DomainParser()(domain_str)
    assert DomainParser()(str(domain)) == domain


def test_duration_variable_not_allowed_in_classical_action() -> None:
    """Test that ?duration is rejected in classical action effects."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :numeric-fluents)
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (>= (f) 0)
            :effect (increase (f) ?duration))
    )
    """)
    with pytest.raises(PDDLParsingError, match="only valid in durative"):
        DomainParser()(domain_str)


def test_duration_variable_not_allowed_as_d_value() -> None:
    """Test that ?duration is rejected as a duration d-value."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration ?duration)
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(ParseError):
        DomainParser()(domain_str)


def test_parse_empty_duration_constraint() -> None:
    """Test parsing of an empty ':duration ()' constraint."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration ()
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert action.duration == Duration()


def test_parse_duration_invalid_time_specifier() -> None:
    """Test that an invalid time specifier (e.g., 'all') in a duration constraint is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (at all (= ?duration 1))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(ParseError):
        DomainParser()(domain_str)


def test_parse_duration_nested_timed_specifier() -> None:
    """Test that nested time specifiers in a duration constraint are rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (at start (at end (= ?duration 1)))
            :condition (at start (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(PDDLParsingError):
        DomainParser()(domain_str)


def test_parse_durative_condition_empty() -> None:
    """Test parsing of an empty ':condition ()'."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition ()
            :effect (at end (p)))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert action.condition == And()


def test_durative_condition_forall_missing_requirement() -> None:
    """Test that 'forall' in a durative condition requires universal-preconditions."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions)
        (:types t1)
        (:predicates (p ?x - t1) (q))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (forall (?x - t1) (at start (p ?x)))
            :effect (at end (q)))
    )
    """)
    with pytest.raises(PDDLMissingRequirementError):
        DomainParser()(domain_str)


def test_parse_durative_condition_forall() -> None:
    """Test parsing of a 'forall' durative condition with the required support."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions :adl)
        (:types t1)
        (:predicates (p ?x - t1) (q))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (forall (?x - t1) (at start (p ?x)))
            :effect (at end (q)))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert isinstance(action.condition, ForallCondition)
    (variable,) = tuple(action.condition.variables)
    assert variable.name == "x"
    assert variable.type_tags == {"t1"}
    inner = action.condition.condition
    assert isinstance(inner, TimedCondition)
    assert inner.time_specifier is TimeSpecifier.START


def test_parse_durative_condition_invalid_timed_gd() -> None:
    """Test that an invalid timed goal descriptor in a durative condition is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at middle (p))
            :effect (at end (p)))
    )
    """)
    with pytest.raises(ParseError):
        DomainParser()(domain_str)


def test_parse_durative_effect_empty() -> None:
    """Test parsing of an empty ':effect ()'."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect ())
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert action.effect == And()


def test_parse_durative_effect_forall() -> None:
    """Test parsing of a 'forall' durative effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions)
        (:types t1)
        (:predicates (p ?x - t1) (q))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (q))
            :effect (forall (?x - t1) (at end (p ?x))))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert isinstance(action.effect, Forall)
    (effect_var,) = tuple(action.effect.variables)
    assert effect_var.name == "x"
    assert effect_var.type_tags == {"t1"}
    inner = action.effect.effect
    assert isinstance(inner, TimedEffect)
    assert inner.time_specifier is TimeSpecifier.END


def test_parse_durative_effect_when() -> None:
    """Test parsing of a conditional ('when') durative effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions :conditional-effects)
        (:predicates (q))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (q))
            :effect (when (at start (q)) (at end (q))))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    effect = action.effect
    assert isinstance(effect, When)
    assert effect.condition == TimedCondition(TimeSpecifier.START, Predicate("q"))
    inner = effect.effect
    assert isinstance(inner, TimedEffect)
    assert inner.time_specifier is TimeSpecifier.END
    assert inner.effect == Predicate("q")
    assert action.effect == When(  # type: ignore
        TimedCondition(TimeSpecifier.START, Predicate("q")),
        TimedEffect(TimeSpecifier.END, Predicate("q")),
    )


def test_parse_durative_effect_invalid_timed_effect() -> None:
    """Test that a timed effect that is not 'at start/end' is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (over all (p)))
    )
    """)
    with pytest.raises(ParseError):
        DomainParser()(domain_str)


def test_parse_durative_effect_conditional_and() -> None:
    """Test parsing of a conjunction inside a timed durative effect."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :durative-actions)
        (:predicates (p) (q))
        (:durative-action a
            :parameters ()
            :duration (= ?duration 1)
            :condition (at start (p))
            :effect (at end (and (p) (q))))
    )
    """)
    action = next(iter(DomainParser()(domain_str).durative_actions))
    assert isinstance(action.effect, TimedEffect)
    assert isinstance(action.effect.effect, And)
    assert {str(operand) for operand in action.effect.effect.operands} == {"(p)", "(q)"}


@pytest.mark.parametrize(
    "action_body,has_precondition,has_effect",
    [
        (":precondition (p ?x)", True, False),
        (":effect (p ?x)", False, True),
        ("", False, False),
    ],
)
def test_action_without_precondition_or_effect(
    action_body, has_precondition, has_effect
) -> None:
    """Check that ':precondition' and ':effect' are optional in an action."""
    domain_str = dedent(f"""
    (define (domain test)
        (:requirements :strips)
        (:predicates (p ?x))
        (:action a
            :parameters (?x)
            {action_body}
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert (action.precondition is not None) == has_precondition
    assert (action.effect is not None) == has_effect
    assert DomainParser()(str(domain)) == domain


def test_variable_name_with_duration_prefix():
    """Test parsing to allow prefix's of ?duration (e.g., ?duration-limit)."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :typing :equality)
        (:types t)
        (:predicates (p ?x - t))
        (:action a
            :parameters (?duration-limit - t ?y - t)
            :precondition (= ?duration-limit ?y)
            :effect (p ?duration-limit)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert isinstance(action.parameters[0], Variable)


def test_parse_object_fluents() -> None:
    """Parse object fluent declarations, terms, and assignments."""
    domain_str = dedent("""
    (define (domain logistics)
        (:requirements :strips :typing :fluents :equality) ; object equality on (location-of ...) requires :equality
        (:types package location)
        (:predicates (at ?p - package ?l - location))
        (:functions (location-of ?p - package) - location)
        (:action move
            :parameters (?p - package ?from - location ?to - location)
            :precondition (and
                (at ?p ?from)
                (= (location-of ?p) ?from))
            :effect (and
                (not (at ?p ?from))
                (at ?p ?to)
                (assign (location-of ?p) ?to))
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert "assign (location-of ?p) ?to" in str(action.effect)


def test_parse_object_fluent_undefined() -> None:
    """Parse undefined object assignment."""
    domain_str = dedent("""
    (define (domain logistics)
        (:requirements :strips :typing :fluents)
        (:types package location)
        (:predicates (at ?p - package ?l - location))
        (:functions (location-of ?p - package) - location)
        (:action clear
            :parameters (?p - package ?l - location)
            :precondition (at ?p ?l)
            :effect (assign (location-of ?p) undefined)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert "undefined" in str(action.effect)


def test_numeric_equality_with_function_terms() -> None:
    """Numeric function terms must resolve to numeric equality."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (x ?v - t))
        (:action a
            :parameters (?v - t)
            :precondition (= (x ?v) (x ?v))
            :effect (p ?v)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert isinstance(action.precondition, FunctionEqualTo)


def test_numeric_assignment_with_function_rhs() -> None:
    """Numeric assignment with a function RHS must not parse as object assignment."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (f ?x - t) (g ?x - t))
        (:action a
            :parameters (?x - t)
            :precondition (p ?x)
            :effect (assign (f ?x) (g ?x))
        )
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert isinstance(action.effect, Assign)


def test_numeric_equality_with_bare_zero_arity_functions() -> None:
    """Bare zero-arity numeric f-heads are legal in equality."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (n) (m))
        (:action a
            :parameters (?x - t)
            :precondition (= n m)
            :effect (p ?x))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.actions))
    assert isinstance(action.precondition, FunctionEqualTo)


def test_numeric_equality_rejects_object_constant() -> None:
    """A declared object constant must not be coerced into a numeric fluent."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:constants c - t)
        (:predicates (p ?x - t))
        (:functions (n))
        (:action a
            :parameters (?x - t)
            :precondition (= (n) c)
            :effect (p ?x))
    )
    """)
    with pytest.raises(
        PDDLParsingError,
        match="Constant 'c' cannot be used in a numeric expression.",
    ):
        DomainParser()(domain_str)


def test_numeric_assign_rejects_object_fluent_value() -> None:
    """An object-valued function cannot be assigned to a numeric fluent."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :fluents)
        (:types t loc)
        (:predicates (p ?x - t))
        (:functions (n ?x - t) - number (loc-of ?x - t) - loc)
        (:action a
            :parameters (?x - t)
            :precondition (p ?x)
            :effect (assign (n ?x) (loc-of ?x)))
    )
    """)
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent cannot be assigned to a numeric fluent.",
    ):
        DomainParser()(domain_str)


def test_durative_object_fluent_assignment() -> None:
    """Object effects are legal inside timed durative effects."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :durative-actions)
        (:types t loc)
        (:predicates (p ?x - t))
        (:functions (loc-of ?x - t) - loc)
        (:durative-action a
            :parameters (?x - t ?l - loc)
            :duration (= ?duration 1)
            :condition (at start (p ?x))
            :effect (at end (assign (loc-of ?x) ?l)))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert "assign (loc-of ?x) ?l" in str(action.effect)


def test_durative_numeric_assignment_with_duration() -> None:
    """A numeric effect may assign the reserved ?duration value."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents :durative-actions)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (n ?x - t))
        (:durative-action a
            :parameters (?x - t)
            :duration (= ?duration 1)
            :condition (at start (p ?x))
            :effect (at end (assign (n ?x) ?duration)))
    )
    """)
    domain = DomainParser()(domain_str)
    action = next(iter(domain.durative_actions))
    assert isinstance(action.effect, TimedEffect)
    assert isinstance(action.effect.effect, Assign)
    assert isinstance(action.effect.effect.operands[1], DurationVariable)


def test_durative_object_assignment_rejects_duration() -> None:
    """?duration is numeric and cannot be used as an object value."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :durative-actions)
        (:types t loc)
        (:predicates (p ?x - t))
        (:functions (loc-of ?x - t) - loc)
        (:durative-action a
            :parameters (?x - t)
            :duration (= ?duration 1)
            :condition (at start (p ?x))
            :effect (at end (assign (loc-of ?x) ?duration)))
    )
    """)
    with pytest.raises(
        PDDLParsingError,
        match="Numeric expression cannot be used as an object value.",
    ):
        DomainParser()(domain_str)


def test_duration_variable_rejected_in_non_durative_assignment() -> None:
    """?duration is only legal inside durative <f-exp-da>."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (n ?x - t))
        (:action a
            :parameters (?x - t)
            :precondition (p ?x)
            :effect (assign (n ?x) ?duration))
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        DomainParser()(domain_str)


def test_object_fluent_correct_path() -> None:
    """Test object-fluent declarations/terms/bare-name/undefined assignments/constant predicate arg."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :equality)
        (:types package location)
        (:constants depot - location)
        (:predicates (at ?p - package ?l - location))
        (:functions (location-of ?p - package) - location)
        (:action park
            :parameters (?p - package)
            :precondition (at ?p depot)
            :effect (assign (location-of ?p) depot)
        )
        (:action clear
            :parameters (?p - package)
            :precondition (at ?p depot)
            :effect (assign (location-of ?p) undefined)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    actions = {a.name: a for a in domain.actions}

    park_eff = actions["park"].effect
    assert isinstance(park_eff, ObjectAssign)
    assert isinstance(park_eff.value, Constant)

    clear_eff = actions["clear"].effect
    assert isinstance(clear_eff, ObjectAssign)
    assert isinstance(clear_eff.value, Undefined)

    precondition = actions["park"].precondition
    assert isinstance(precondition, Predicate)
    assert precondition.terms[1] == Constant("depot")


def test_object_function_requires_object_fluents() -> None:
    """Test that declaring an object-valued function without :object-fluents raises the missing-requirement error."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing)
        (:types t)
        (:predicates (p ?x - t))
        (:functions (loc ?x - t) - t)
    )
    """)
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :object-fluents not found.",
    ):
        DomainParser()(domain_str)


def test_object_function_requires_typing() -> None:
    """Test that declaring an object-valued function without :typing raises the missing-requirement error."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :object-fluents)
        (:predicates (p))
        (:functions (loc) - thing)
    )
    """)
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :typing not found.",
    ):
        DomainParser()(domain_str)


def test_object_function_either_return_type() -> None:
    """Test parsing and formatting an object function with an (either ...) return type."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents)
        (:types a b)
        (:predicates (p ?x - a))
        (:functions (loc ?x - a) - (either a b))
        (:action act
            :parameters (?x - a)
            :precondition (p ?x)
            :effect (p ?x)
        )
    )
    """)
    domain = DomainParser()(domain_str)
    assert next(iter(domain.functions.values())) == frozenset({"a", "b"})
    assert "(either a b)" in str(domain)


def test_object_function_either_return_type_invalid() -> None:
    """Test that an (either ...) return type containing an unavailable type is rejected by validation."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents)
        (:types a)
        (:predicates (p ?x - a))
        (:functions (loc ?x - a) - (either a b))
        (:action act
            :parameters (?x - a)
            :precondition (p ?x)
            :effect (p ?x)
        )
    )
    """)
    with pytest.raises(
        PDDLValidationError, match="function return type 'b' is not in available types"
    ):
        DomainParser()(domain_str)


def test_numeric_effect_requires_numeric_fluents() -> None:
    """Test that a numeric effect requires the :numeric-fluents requirement."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing)
        (:types t)
        (:predicates (p))
        (:functions (f))
        (:action a
            :parameters ()
            :precondition (p)
            :effect (increase (f) 1)
        )
    )
    """)
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :numeric-fluents not found.",
    ):
        DomainParser()(domain_str)


@pytest.mark.parametrize(
    "domain_str, match",
    [
        (
            """
            (define (domain test)
                (:requirements :strips :typing :numeric-fluents)
                (:types t) (:predicates (p)) (:functions (n))
                (:action a
                    :parameters ()
                    :precondition (p)
                    :effect (assign (n) undefined)
                )
            )
            """,
            "'undefined' is only valid for object fluents.",
        ),
        (
            """
            (define (domain test)
                (:requirements :strips :typing :numeric-fluents)
                (:types t) (:predicates (p)) (:functions (n ?x - t))
                (:action a
                    :parameters (?x - t)
                    :precondition (p)
                    :effect (assign (n ?x) ?x)
                )
            )
            """,
            "Numeric assignment cannot use a variable as a value.",
        ),
        (
            """
            (define (domain test)
                (:requirements :strips :typing)
                (:types t) (:predicates (p)) (:functions (f) (g))
                (:action a
                    :parameters ()
                    :precondition (p)
                    :effect (assign (f) (g))
                )
            )
            """,
            "Missing PDDL requirement, :numeric-fluents not found.",
        ),
        (
            """
            (define (domain test)
                (:requirements :strips :typing :numeric-fluents)
                (:types t) (:constants c - t) (:predicates (p)) (:functions (f))
                (:action a
                    :parameters ()
                    :precondition (p)
                    :effect (assign (f) c)
                )
            )
            """,
            "Constant 'c' cannot be used in a numeric expression.",
        ),
    ],
)
def test_numeric_assignment_error_paths(domain_str: str, match: str) -> None:
    """Test invalid numeric assign vals: undefined/variable/function expr w/o :numeric-fluents and object constant."""
    with pytest.raises(PDDLParsingError, match=match):
        DomainParser()(dedent(domain_str))


def test_numeric_assign_resolves_bare_zero_arity_function() -> None:
    """Test that a bare zero-arity numeric function on the RHS of an assignment resolves to a numeric function."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p)) (:functions (f) (g))
        (:action a
            :parameters ()
            :precondition (p)
            :effect (assign (f) g)
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    assert isinstance(action.effect, Assign)


def test_numeric_function_cannot_be_predicate_term() -> None:
    """Test that a numeric function cannot be used where an object term is expected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p ?x - t)) (:functions (f))
        (:action a
            :parameters ()
            :precondition (p (f))
            :effect (p (f))
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="Numeric function cannot be used as a term."
    ):
        DomainParser()(domain_str)


def test_numeric_equality_requires_numeric_fluents() -> None:
    """Test that numeric equality requires the :numeric-fluents requirement."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing)
        (:types t) (:predicates (p)) (:functions (f))
        (:action a
            :parameters ()
            :precondition (= (f) 1)
            :effect (p)
        )
    )
    """)
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :numeric-fluents not found.",
    ):
        DomainParser()(domain_str)


@pytest.mark.parametrize(
    "domain_str, match",
    [
        (
            """
            (define (domain test)
                (:requirements :strips :typing :numeric-fluents)
                (:types t) (:constants c - t) (:predicates (p)) (:functions (n))
                (:action a
                    :parameters ()
                    :precondition (= c 1)
                    :effect (p)
                )
            )
            """,
            "Constant 'c' cannot be used in a numeric expression.",
        ),
        (
            """
            (define (domain test)
                (:requirements :strips :typing :numeric-fluents)
                (:types t) (:predicates (p)) (:functions (f))
                (:action a
                    :parameters (?x - t)
                    :precondition (= ?x 1)
                    :effect (p)
                )
            )
            """,
            "Variable is not allowed in numeric equality.",
        ),
        (
            """
            (define (domain test)
                (:requirements :strips :typing :numeric-fluents :object-fluents)
                (:types t) (:predicates (p))
                (:functions (f) - number (loc) - t)
                (:action a
                    :parameters ()
                    :precondition (= (loc) 1)
                    :effect (p)
                )
            )
            """,
            "Cannot mix object and numeric equality.",
        ),
    ],
)
def test_numeric_equality_error_paths(domain_str: str, match: str) -> None:
    """Test invalid numeric equality operands: an object constant, a variable, and a mix of object and numeric terms."""
    with pytest.raises(PDDLParsingError, match=match):
        DomainParser()(dedent(domain_str))


def test_equality_name_resolves_zero_arity_object_function() -> None:
    """Test that a bare zero-arity object fluent used in equality resolves to an ObjectFunction."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :equality)
        (:types t) (:constants c - t) (:predicates (p)) (:functions (loc) - t)
        (:action a
            :parameters ()
            :precondition (= loc c)
            :effect (p)
        )
    )
    """)
    action = next(iter(DomainParser()(domain_str).actions))
    assert isinstance(action.precondition, EqualTo)


def test_equality_name_rejects_function_with_arity() -> None:
    """Test that a bare function name with nonzero arity cannot be used as an equality operand."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p)) (:functions (f ?x - t) (n))
        (:action a
            :parameters (?x - t)
            :precondition (= f 1)
            :effect (p)
        )
    )
    """)
    with pytest.raises(PDDLParsingError, match="Function 'f' requires 1 arguments."):
        DomainParser()(domain_str)


def test_equality_name_rejects_unknown_name() -> None:
    """Test that an equality operand that is neither a constant nor a function is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :equality)
        (:types t) (:constants c - t) (:predicates (p)) (:functions (loc) - t)
        (:action a
            :parameters ()
            :precondition (= zzz c)
            :effect (p)
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="Name 'zzz' is neither a constant nor a function."
    ):
        DomainParser()(domain_str)


def test_numeric_name_rejects_object_fluent() -> None:
    """Test that a bare object fluent cannot be used as the value of a numeric assignment."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents :object-fluents)
        (:types t) (:predicates (p))
        (:functions (f) - number (loc) - t)
        (:action a
            :parameters ()
            :precondition (p)
            :effect (assign (f) loc)
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent 'loc' cannot be used in a numeric expression.",
    ):
        DomainParser()(domain_str)


def test_numeric_name_rejects_for_unknown_name() -> None:
    """Test that an undeclared bare name falls back to a zero-arity numeric function."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p)) (:functions (f))
        (:action a
            :parameters ()
            :precondition (p)
            :effect (assign (f) zzz)
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="Name 'zzz' is neither a constant nor a function."
    ):
        DomainParser()(domain_str)


def test_f_head_base_zero_arity_function() -> None:
    """Test that a bare zero-arity numeric function is accepted as an f-head."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p)) (:functions (f))
        (:action a
            :parameters ()
            :precondition (p)
            :effect (increase f 1)
        )
    )
    """)
    DomainParser()(domain_str)


def test_f_head_rejects_object_fluent() -> None:
    """Test that an object fluent cannot be used as an f-head in a numeric expression."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents :object-fluents)
        (:types t) (:predicates (p))
        (:functions (loc) - t (f) - number)
        (:action a
            :parameters ()
            :precondition (p)
            :effect (increase (loc) 1)
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent 'loc' only supports the 'assign' operator.",
    ):
        DomainParser()(domain_str)


def test_f_head_rejects_wrong_arity() -> None:
    """Test that an f-head application with the wrong number of terms is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p)) (:functions (f ?x - t))
        (:action a
            :parameters ()
            :precondition (p)
            :effect (increase (f) 1)
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="Function 'f' expects 1 arguments, got 0."
    ):
        DomainParser()(domain_str)


def test_function_term_rejects_wrong_arity() -> None:
    """Test that an object function term with the wrong number of terms is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p ?x - t)) (:functions (f ?x - t))
        (:action a
            :parameters (?x - t)
            :precondition (p (f))
            :effect (p ?x)
        )
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="Function 'f' expects 1 arguments, got 0."
    ):
        DomainParser()(domain_str)


def test_function_term_rejects_undeclared_function() -> None:
    """Test that an undeclared function term is rejected when the domain already declares functions."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p ?x - t)) (:functions (f ?x - t))
        (:action a
            :parameters (?x - t)
            :precondition (p (nope ?x))
            :effect (p ?x)
        )
    )
    """)
    with pytest.raises(PDDLParsingError, match="Function 'nope' is not declared."):
        DomainParser()(domain_str)


def test_durative_numeric_expression_requires_numeric_fluents() -> None:
    """Test that a numeric expression inside a durative action requires :numeric-fluents."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :durative-actions)
        (:types t) (:predicates (p ?x - t))
        (:functions (f ?x - t) (g ?x - t))
        (:durative-action a
            :parameters (?x - t)
            :duration (= ?duration 1)
            :condition (at start (p ?x))
            :effect (at end (and (p ?x) (increase (f ?x) (g ?x))))
        )
    )
    """)
    with pytest.raises(
        PDDLMissingRequirementError,
        match="Missing PDDL requirement, :numeric-fluents not found.",
    ):
        DomainParser()(domain_str)


def test_duration_variable_rejected_in_nested_equality() -> None:
    """Test that ?duration nested in equality arithmetic is rejected."""
    domain_str = dedent("""
    (define (domain test-domain)
        (:requirements :numeric-fluents)
        (:predicates (p))
        (:action a
            :parameters ()
            :precondition (= (+ ?duration 1) 2)
            :effect (p))
    )
    """)
    with pytest.raises(
        PDDLParsingError, match="'?duration' is only valid in durative actions."
    ):
        DomainParser()(domain_str)


def test_resolver_assignment_guards() -> None:
    """Test resolver assignment guards directly."""
    transformer = DomainTransformer()
    transformer.set_functions({"loc": ObjectFunction("loc", type_tags={"t"})})
    with pytest.raises(PDDLMissingRequirementError):
        transformer._resolver.resolve_assignment(
            "assign", ObjectFunction("loc"), Constant("c")
        )
    transformer.set_requirements({Requirements.NUMERIC_FLUENTS})
    with pytest.raises(PDDLParsingError, match="Unrecognized assign operator"):
        transformer._resolver.resolve_assignment(
            "mul", NumericFunction("f"), NumericValue(1)
        )


def test_assignment_value_division_is_parsed() -> None:
    """Test that division is supported inside an assignment value."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t)
        (:predicates (p))
        (:functions (f))
        (:action act
            :parameters ()
            :precondition (p)
            :effect (assign (f) (/ 4 2)))
    )
    """)
    effect = next(iter(DomainParser()(domain_str).actions)).effect
    assert isinstance(effect, Assign)
    assert isinstance(effect.operands[1], Divide)


def test_comparison_requires_numeric_fluents() -> None:
    """Test that a numeric comparison requires :numeric-fluents."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing)
        (:types t) (:predicates (p)) (:functions (f))
        (:action act
            :parameters ()
            :precondition (> (f) 0)
            :effect (p))
    )
    """)
    with pytest.raises(PDDLMissingRequirementError, match=":numeric-fluents"):
        DomainParser()(domain_str)


def test_f_head_rejects_object_fluent_in_numeric_comparison() -> None:
    """Test that an object fluent used as an f-head is rejected."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents :object-fluents)
        (:types t) (:predicates (p))
        (:functions (loc) - t (f) - number)
        (:action act
            :parameters ()
            :precondition (> (loc) 1)
            :effect (p))
    )
    """)
    with pytest.raises(
        PDDLParsingError,
        match="Object fluent 'loc' cannot be used in a numeric expression.",
    ):
        DomainParser()(domain_str)


def test_f_head_bare_zero_arity_function_in_comparison() -> None:
    """Test that a bare 0-arity function is accepted as an f-head."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types t) (:predicates (p)) (:functions (f))
        (:action act
            :parameters ()
            :precondition (> f 0)
            :effect (p))
    )
    """)
    domain = DomainParser()(domain_str)
    assert isinstance(next(iter(domain.actions)).precondition, GreaterThan)


def test_function_duplicate_declaration_raises_parsing_error() -> None:
    """Test that duplicate function declaration are reported as parsing errors."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing)
        (:types t) (:predicates (p))
        (:functions (f) (f))
    )
    """)
    with pytest.raises(PDDLParsingError, match="duplicate name"):
        DomainParser()(domain_str)


def test_derived_predicate_updates_numeric_function_terms() -> None:
    """Test that type tags propagate into numeric function terms of a derived predicate."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :numeric-fluents)
        (:types mytype)
        (:predicates (P ?v - mytype) (Q ?v))
        (:functions (cost ?x - mytype))
        (:derived (P ?v)
            (> (cost ?v) 0))
    )
    """)
    axiom = next(iter(DomainParser()(domain_str).derived_predicates))
    condition = axiom.condition
    assert isinstance(condition, GreaterThan)
    numeric_func = condition.operands[0]
    assert isinstance(numeric_func, NumericFunction)
    assert numeric_func.terms[0].type_tags == {"mytype"}


def test_derived_predicate_updates_object_function_terms() -> None:
    """Test that type tags propagate into object function terms of a derived predicate."""
    domain_str = dedent("""
    (define (domain test)
        (:requirements :strips :typing :object-fluents :equality)
        (:types mytype)
        (:predicates (P ?v - mytype) (Q ?v))
        (:functions (loc ?x - mytype) - mytype)
        (:derived (P ?v)
            (= (loc ?v) ?v))
    )
    """)
    axiom = next(iter(DomainParser()(domain_str).derived_predicates))
    condition = axiom.condition
    assert isinstance(condition, EqualTo)
    object_func = condition.left
    assert isinstance(object_func, ObjectFunction)
    assert object_func.terms[0].type_tags == {"mytype"}
