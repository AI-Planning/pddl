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

"""Symbol-aware resolution for overloaded PDDL constructs.

PDDL 3.1 uses the same surface syntax for numeric and object function
applications. This module is the single source that decides what a value is,
using the domain's :functions and :constants declarations.
"""

from typing import TYPE_CHECKING, Optional, Sequence, Union, cast

from lark import Token

from pddl.custom_types import name, namelike
from pddl.exceptions import PDDLMissingRequirementError, PDDLParsingError
from pddl.logic.functions import (
    Assign,
    Decrease,
    DurationVariable,
    FunctionExpression,
    Increase,
    NumericFunction,
    NumericValue,
    ObjectAssign,
    ObjectFunction,
    ScaleDown,
    ScaleUp,
    Undefined,
)
from pddl.logic.functions import (
    EqualTo as FunctionEqualTo,
)
from pddl.logic.predicates import EqualTo
from pddl.logic.terms import Constant, Term, Variable
from pddl.parser.symbols import Symbols
from pddl.requirements import Requirements

if TYPE_CHECKING:
    from pddl.parser.domain import DomainTransformer


class Resolver:
    """Resolve overloaded PDDL names against the current domain declarations.

    The resolver is stateless; the mutable symbol tables live on DomainTransformer.
    """

    def __init__(self, symbols: "DomainTransformer") -> None:
        """Store the transformer that owns the symbol tables."""
        self._symbols = symbols

    # ---------------------------------------------------------------------------
    # Function expressions
    # ---------------------------------------------------------------------------
    def resolve_function_application(
        self, function_name: namelike, terms: Sequence[Term]
    ) -> Union[NumericFunction, ObjectFunction]:
        """Resolve (<name> <term>*) to a numeric or object function call."""
        key = name(function_name)
        declaration = self._symbols._functions_by_name.get(key)

        if declaration is None:
            # w/ :functions table, an unknown name is an error. w/o a
            # table (standalone problem), default to an object function
            if self._symbols._functions_by_name:
                raise PDDLParsingError(f"Function '{key}' is not declared.")
            return ObjectFunction(key, *terms)

        # Arity is declaration-dependent and must be checked here
        if declaration.arity != len(terms):
            raise PDDLParsingError(
                f"Function '{key}' expects {declaration.arity} arguments, "
                f"got {len(terms)}."
            )

        # Object-returning functions are terms, not numeric expressions
        if isinstance(declaration, ObjectFunction):
            self._require(Requirements.OBJECT_FLUENTS)
            return ObjectFunction(key, *terms, type_tags=declaration.type_tags)

        return NumericFunction(key, *terms)

    def resolve_name(
        self, token: namelike, *, numeric: Optional[bool] = None
    ) -> Union[Constant, NumericFunction, ObjectFunction]:
        """Resolve a bare name in a value context."""
        # numeric=True forces a numeric reading
        # numeric=False forces an object reading
        # None lets the declaration decide
        key = name(token)
        declaration = self._symbols._functions_by_name.get(key)

        if declaration is not None:
            # A bare function name is only legal for 0-arity functions
            if declaration.arity != 0:
                raise PDDLParsingError(
                    f"Function '{key}' requires {declaration.arity} arguments."
                )
            if isinstance(declaration, ObjectFunction):
                # Object function in a numeric context is a mixed-kind error
                if numeric:
                    raise PDDLParsingError(
                        f"Object fluent '{key}' cannot be used in a numeric expression."
                    )
                return ObjectFunction(key, type_tags=declaration.type_tags)
            # Numeric function in an object context is a mixed-kind error
            if numeric is False:
                raise PDDLParsingError(
                    f"Numeric function '{key}' cannot be used as an object value."
                )
            return NumericFunction(key)

        constant = self._symbols._constants_by_name.get(key)
        if constant is not None:
            # Constants are object terms, they cannot be numeric operands
            if numeric:
                raise PDDLParsingError(
                    f"Constant '{key}' cannot be used in a numeric expression."
                )
            return constant

        # No declarations at all (standalone problem). Deliberate permissive
        # fallback; strict validation requires a domain
        if (
            not self._symbols._functions_by_name
            and not self._symbols._constants_by_name
        ):
            return NumericFunction(key) if numeric is not False else Constant(key)

        raise PDDLParsingError(f"Name '{key}' is neither a constant nor a function.")

    def resolve_numeric_operand(self, value) -> FunctionExpression:
        """Force a generic value into a numeric expression operand."""
        value = self._convert_token(value)

        # Literal numeric values are already correct
        if isinstance(value, NumericValue):
            return value
        if isinstance(value, ObjectFunction):
            # Standalone problem parsing: no :functions table, so an
            # untyped function application is treated as numeric here
            if not self._symbols._functions_by_name and not value.type_tags:
                return NumericFunction(value.name, *value.terms)
            raise PDDLParsingError(
                "Object fluent cannot be used in a numeric expression."
            )

        # Variables are object terms, never numeric expressions
        if isinstance(value, Variable):
            raise PDDLParsingError("Variable is not allowed in a numeric expression.")

        # NumericFunction, DurationVariable, and arithmetic nodes are all FunctionExpression.
        # ?duration is allowed here; durative-context check is performed by resolve_numeric_value
        if isinstance(value, FunctionExpression):
            return value

        # Constants are object terms, not numeric operands
        if isinstance(value, Constant):
            raise PDDLParsingError(
                f"Constant '{value.name}' cannot be used in a numeric expression."
            )
        if isinstance(
            value, (Token, str)
        ):  # A bare NAME must resolve to a 0-arity numeric function
            return cast(NumericFunction, self.resolve_name(value, numeric=True))
        raise PDDLParsingError(f"Unexpected numeric operand: {value!r}")

    # ---------------------------------------------------------------------------
    # Numeric expressions
    # ---------------------------------------------------------------------------
    def resolve_numeric_value(self, value, *, durative: bool) -> FunctionExpression:
        """Force and validate the right-hand side of a numeric assignment."""
        value = self._convert_token(value)

        # undefined is object-only
        if isinstance(value, Undefined):
            raise PDDLParsingError("'undefined' is only valid for object fluents.")

        # Variables cannot be numeric assignment values
        if isinstance(value, Variable):
            raise PDDLParsingError(
                "Numeric assignment cannot use a variable as a value."
            )

        # ?duration is legal only in durative numeric effects
        if isinstance(value, DurationVariable):
            if not durative:
                raise PDDLParsingError("'?duration' is only valid in durative actions.")
            return value

        # Object functions cannot be assigned to numeric fluents
        if isinstance(value, ObjectFunction):
            raise PDDLParsingError(
                "Object fluent cannot be assigned to a numeric fluent."
            )

        # NumericFunction, NumericValue, and arithmetic expressions are valid
        # If ?duration appears nested inside arithmetic, enforce durative context
        if isinstance(value, FunctionExpression):
            if not durative and self._contains_duration_variable(value):
                raise PDDLParsingError("'?duration' is only valid in durative actions.")
            return value
        if isinstance(value, Constant):  # constants are not numeric values
            raise PDDLParsingError(
                f"Constant '{value.name}' cannot be used in a numeric expression."
            )
        if isinstance(
            value, (Token, str)
        ):  # A bare NAME must resolve to a 0-arity numeric function
            return cast(NumericFunction, self.resolve_name(value, numeric=True))
        raise PDDLParsingError(f"Unexpected assignment value: {value!r}")

    # ---------------------------------------------------------------------------
    # Object expressions
    # ---------------------------------------------------------------------------
    def resolve_object_value(self, value) -> Union[Term, Undefined]:
        """Force and validate the right-hand side of an object assignment."""
        value = self._convert_token(value)

        # Undefined and all object terms are valid object values
        if isinstance(value, (Undefined, Term)):
            return value

        # All numeric expressions are FunctionExpression
        if isinstance(value, FunctionExpression):
            raise PDDLParsingError(
                "Numeric expression cannot be used as an object value."
            )

        # A bare NAME can still be a constant / 0-arity object function
        # resolve_name(..., numeric=False) raises for numeric declarations
        if isinstance(value, (Token, str)):
            return cast(
                Union[Constant, ObjectFunction], self.resolve_name(value, numeric=False)
            )

        raise PDDLParsingError(f"Unexpected assignment value: {value!r}")

    def _resolve_operand(self, node):
        """Resolve an equality operand to a symbol object.

        With a :functions table, function declarations win over constants.
        W/o table, keeps constant reading for standalone problems.
        """
        if not isinstance(node, (Token, str)):
            return node
        if self._symbols._functions_by_name:
            return self.resolve_name(node)
        n = name(node)
        return self._symbols._constants_by_name.get(n, Constant(n))

    # equality
    def resolve_equality(self, left, right):
        """Resolve '=' as object equality or numeric equality."""
        # Convert tokens and resolve bare names before classifying operands
        left, right = (
            self._resolve_operand(self._convert_token(x)) for x in (left, right)
        )

        # ?duration is not an equality operand, even when nested
        if self._contains_duration_variable(left) or self._contains_duration_variable(
            right
        ):
            raise PDDLParsingError("'?duration' is only valid in durative actions.")

        # Standalone problem parsing (no :functions table), so an untyped object
        # function next to numeric expression is treated as numeric
        if not self._symbols._functions_by_name:
            if (
                isinstance(left, ObjectFunction)
                and not left.type_tags
                and isinstance(right, FunctionExpression)
            ):
                left = NumericFunction(left.name, *left.terms)
            if (
                isinstance(right, ObjectFunction)
                and not right.type_tags
                and isinstance(left, FunctionExpression)
            ):
                right = NumericFunction(right.name, *right.terms)

        object_terms = (Constant, Variable, ObjectFunction)
        both_objects = isinstance(left, object_terms) and isinstance(
            right, object_terms
        )
        both_numeric = isinstance(left, FunctionExpression) and isinstance(
            right, FunctionExpression
        )

        # Object equality requires :equality
        if both_objects:
            self._require(Requirements.EQUALITY)
            return EqualTo(left, right)
        # Numeric equality requires :numeric-fluents
        if both_numeric:
            self._require(Requirements.NUMERIC_FLUENTS)
            return FunctionEqualTo(left, right)

        # A variable next to a numeric operand is not numeric equality
        if isinstance(left, Variable) or isinstance(right, Variable):
            raise PDDLParsingError("Variable is not allowed in numeric equality.")

        # Raise message when a declared constant is used numerically
        if isinstance(left, Constant) and isinstance(right, FunctionExpression):
            raise PDDLParsingError(
                f"Constant '{left.name}' cannot be used in a numeric expression."
            )
        if isinstance(right, Constant) and isinstance(left, FunctionExpression):
            raise PDDLParsingError(
                f"Constant '{right.name}' cannot be used in a numeric expression."
            )
        raise PDDLParsingError("Cannot mix object and numeric equality.")

    # init
    def resolve_init(self, lhs, rhs):
        """Resolve an (= <basic-function-term> <number|name>) init element."""
        # No :functions table (standalone problem). Preserve object reading
        # for a NAME right-hand side
        if not self._symbols._functions_by_name:
            return self._resolve_init_standalone(lhs, rhs)

        # Validate and normalize the LHS against its declaration
        lhs = self._coerce_init_lhs(lhs)
        if isinstance(rhs, (int, float)):
            self._reject_object_eq_number(lhs, rhs)
            # Numeric RHS is only legal when LHS is numeric function
            if not isinstance(lhs, NumericFunction):
                raise PDDLParsingError(f"Invalid numeric :init equality for {lhs!r}.")

            # total-cost is enabled by :action-cost, not :numeric-fluents
            # Requirement is validated by Problem.check/Functions
            if lhs.name != Symbols.TOTAL_COST.value:
                self._require(Requirements.NUMERIC_FLUENTS)
            return FunctionEqualTo(lhs, NumericValue(rhs))

        rhs_key = name(rhs)
        rhs_function = self._symbols._functions_by_name.get(rhs_key)
        rhs_constant = self._symbols._constants_by_name.get(rhs_key)

        # LHS kind decides whether this is object or numeric equality
        if isinstance(lhs, ObjectFunction):
            return self._init_object_eq(lhs, rhs_key, rhs_function, rhs_constant)
        if isinstance(lhs, NumericFunction):
            return self._init_numeric_eq(lhs, rhs_key, rhs_function, rhs_constant)
        raise PDDLParsingError(f"Invalid :init equality for {lhs!r}.")

    @staticmethod
    def _reject_object_eq_number(lhs, rhs):
        if isinstance(lhs, ObjectFunction):
            raise PDDLParsingError(
                "Cannot mix object and numeric equality: "
                f"'{lhs.name}' is an object but {rhs} is a number."
            )

    def _resolve_init_standalone(self, lhs, rhs):
        """Resolve init equality without a Domain.

        Without declarations we cannot distinguish numeric from object
        function, so a NAME RHS keeps the object reading.
        """
        if isinstance(rhs, (int, float)):
            self._reject_object_eq_number(lhs, rhs)
            # Numeric RHS requires a numeric function LHS even w/o :functions table
            if not isinstance(lhs, NumericFunction):
                raise PDDLParsingError(f"Invalid numeric :init equality for {lhs!r}.")
            return FunctionEqualTo(lhs, NumericValue(rhs))

        if isinstance(lhs, NumericFunction):
            lhs = ObjectFunction(lhs.name, *lhs.terms)
        rhs_key = name(rhs)
        rhs_term = self._symbols._constants_by_name.get(rhs_key, Constant(rhs_key))
        return EqualTo(lhs, rhs_term)

    def _coerce_init_lhs(self, lhs):
        """Validate the LHS against its declaration and retype it if needed."""
        if not isinstance(lhs, (NumericFunction, ObjectFunction)):
            return lhs
        declaration = self._symbols._functions_by_name.get(name(lhs.name))
        if declaration is None:
            raise PDDLParsingError(f"Function '{lhs.name}' is not declared.")
        if declaration.arity != len(lhs.terms):
            raise PDDLParsingError(
                f"Function '{lhs.name}' expects {declaration.arity} "
                f"arguments, got {len(lhs.terms)}."
            )

        # Re-align the LHS kind w/ declaration, in case grammar produced
        # a neutral function node
        if isinstance(declaration, ObjectFunction) and not isinstance(
            lhs, ObjectFunction
        ):
            return ObjectFunction(lhs.name, *lhs.terms, type_tags=declaration.type_tags)
        if isinstance(declaration, NumericFunction) and not isinstance(
            lhs, NumericFunction
        ):
            return NumericFunction(lhs.name, *lhs.terms)
        return lhs

    @staticmethod
    def _require_zero_arity(function, key):
        """Require that a :init RHS function is zero-arity so it can act as a value."""
        if function.arity != 0:
            raise PDDLParsingError(
                f"Function '{key}' requires {function.arity} arguments."
            )

    def _init_object_eq(self, lhs, rhs_key, rhs_function, rhs_constant):
        """Resolve object-function equality in :init."""
        # Numeric RHS is a mixed-kind error
        if isinstance(rhs_function, NumericFunction):
            raise PDDLParsingError(
                "Cannot mix object and numeric equality: "
                f"'{lhs.name}' is an object but '{rhs_key}' is numeric."
            )
        if isinstance(rhs_function, ObjectFunction):
            self._require_zero_arity(rhs_function, rhs_key)
            rhs_term = ObjectFunction(rhs_key, type_tags=rhs_function.type_tags)
        elif rhs_constant is not None:
            rhs_term = rhs_constant
        else:
            raise PDDLParsingError(
                f"Name '{rhs_key}' is neither a constant nor an object function."
            )
        self._require(Requirements.OBJECT_FLUENTS)
        return EqualTo(lhs, rhs_term)

    def _init_numeric_eq(self, lhs, rhs_key, rhs_function, rhs_constant):
        """Resolve numeric-function equality in :init."""
        # A bare NAME RHS may resolve to a declared 0-arity function
        # Treat that as a function value; otherwise it must be a constant
        if isinstance(rhs_function, NumericFunction):
            self._require_zero_arity(rhs_function, rhs_key)
            self._require(Requirements.NUMERIC_FLUENTS)
            return FunctionEqualTo(lhs, NumericFunction(rhs_key))
        if isinstance(rhs_function, ObjectFunction) or rhs_constant is not None:
            raise PDDLParsingError(
                "Cannot mix numeric and object equality: "
                f"'{lhs.name}' is numeric but '{rhs_key}' is an object."
            )
        raise PDDLParsingError(f"Function '{rhs_key}' is not declared.")

    # assignment
    def resolve_assignment(
        self, operator, target, value, *, durative: bool = False
    ) -> Union[Assign, ObjectAssign, ScaleUp, ScaleDown, Increase, Decrease]:
        """Build an Assign/ObjectAssign/Increase/... from a unified assignment."""
        # A bare target is a NAME token; a parenthesized target is a resolved
        # NumericFunction/ObjectFunction from function_application
        bare_target = isinstance(target, (Token, str))
        if bare_target:
            target_function = self.resolve_name(target)
        elif isinstance(target, (NumericFunction, ObjectFunction)):
            target_function = target
        else:
            raise PDDLParsingError(f"Invalid assignment target: {target!r}")

        # resolve_name may return a Constant for a bare non-function name
        if not isinstance(target_function, (NumericFunction, ObjectFunction)):
            raise PDDLParsingError(f"Invalid assignment target: {target!r}")

        if isinstance(target_function, ObjectFunction):
            return self._resolve_object_assignment(
                operator, target_function, value, bare_target=bare_target
            )
        return self._resolve_numeric_assignment(
            operator, target_function, value, durative=durative
        )

    def _resolve_object_assignment(
        self, operator, target: ObjectFunction, value, *, bare_target: bool
    ) -> ObjectAssign:
        """Resolve (assign <object-function> <term>|undefined)."""
        # BNF object assignment uses <function-term> which is parenthesized
        if bare_target:
            raise PDDLParsingError("Object fluent target must be parenthesized.")
        self._require(Requirements.OBJECT_FLUENTS)

        # Object fluents support only the assign operator
        if operator != Symbols.ASSIGN.value:
            raise PDDLParsingError(
                f"Object fluent '{target.name}' only supports the 'assign' operator."
            )
        return ObjectAssign(target, self.resolve_object_value(value))

    def _resolve_numeric_assignment(
        self, operator, target: NumericFunction, value, *, durative: bool
    ) -> Union[Assign, ScaleUp, ScaleDown, Increase, Decrease]:
        """Resolve a numeric assignment, including the total-cost special case."""
        if target.name == Symbols.TOTAL_COST.value:
            # :action-costs enables this limited total-cost use. The actual
            # requirement is checked by Domain/Functions validation
            if operator != Symbols.INCREASE.value:
                raise PDDLParsingError(
                    "'total-cost' may only be used with the 'increase' operator."
                )
        else:
            self._require(Requirements.NUMERIC_FLUENTS)

        numeric_value = self.resolve_numeric_value(value, durative=durative)
        if operator == Symbols.ASSIGN.value:
            return Assign(target, numeric_value)

        # Other numeric operators map directly to their effect classes
        effect_cls = {
            Symbols.SCALE_UP.value: ScaleUp,
            Symbols.SCALE_DOWN.value: ScaleDown,
            Symbols.INCREASE.value: Increase,
            Symbols.DECREASE.value: Decrease,
        }.get(operator)
        if effect_cls is None:
            raise PDDLParsingError(f"Unrecognized assign operator: {operator}")
        return cast(
            Union[Assign, ScaleUp, ScaleDown, Increase, Decrease],
            effect_cls(target, numeric_value),
        )

    # ---------------------------------------------------------------------------
    # Utils
    # ---------------------------------------------------------------------------
    def _require(self, requirement: Requirements) -> None:
        """Raise if the current requirement set does not enable something."""
        # Parser-time requirement check. Domain/Problem validation repeats the
        # declaration-level parts for constructed ASTs
        if not self._symbols._has_requirement(requirement):
            raise PDDLMissingRequirementError(requirement)

    def _convert_token(self, value):
        """Turn raw Lark tokens into corresponding PDDL value where possible."""
        if not isinstance(value, Token):
            return value

        # Numeric literals arrive as NUMBER tokens from `value`
        if value.type == "NUMBER":
            return NumericValue(float(value) if "." in value else int(value))

        # `?duration`` is a special numeric value, valid only in durative context
        # durative flag is checked later by resolve_numeric_value
        if value.type == "DURATION_VAR":
            return DurationVariable()

        # `undefined` is an object-fluent value; target-type check happens
        # in resolve_object_value / resolve_numeric_value
        if value.type == "UNDEFINED":
            return Undefined()

        # Variables may already be declared as action parameters. Reuse the
        # typed Variable instead of creating an untyped one
        if value.type == "VARIABLE":
            key = name(str(value)[1:])
            parameter = self._symbols._current_parameters_by_name.get(key)
            return parameter if parameter is not None else Variable(key)

        # NAME: the caller decides whether it is a constant or a function.
        return value

    @staticmethod
    def _contains_duration_variable(value) -> bool:
        """Recursively check for ?duration inside a numeric expression."""
        if isinstance(value, DurationVariable):
            return True
        operands = getattr(
            value, "operands", None
        )  # Binary operators expose `operands`
        if operands is not None:
            return any(Resolver._contains_duration_variable(x) for x in operands)
        operand = getattr(value, "operand", None)  # UnaryMinus exposes `operand`
        if operand is not None:
            return Resolver._contains_duration_variable(operand)
        terms = getattr(
            value, "terms", None
        )  # NumericFunction exposes its argument as `terms`
        if terms is not None:
            return any(Resolver._contains_duration_variable(x) for x in terms)
        return False
