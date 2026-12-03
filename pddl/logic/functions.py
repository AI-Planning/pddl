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

"""This class implements PDDL functions."""

import functools
from abc import abstractmethod
from collections.abc import Collection, Mapping
from typing import Optional, Sequence, Union, cast

from pddl.custom_types import namelike, parse_function
from pddl.helpers.base import assert_
from pddl.helpers.cache_hash import cache_hash
from pddl.logic.base import Atomic, BinaryOpMetaclass, Formula
from pddl.logic.terms import Term, Variable, instantiate_term
from pddl.parser.symbols import Symbols, TemporalSymbols


@cache_hash
class FunctionExpression(Atomic):
    """A class for all the function expressions."""

    @abstractmethod
    def instantiate(self, mapping: Mapping[Variable, Term]) -> Formula:
        """Instantiate the formula with a mapping from variables to terms."""
        raise NotImplementedError()


@cache_hash
@functools.total_ordering
class NumericFunction(FunctionExpression):
    """A class for a numeric function."""

    def __init__(self, name: namelike, *terms: Term):
        """Initialize the function."""
        self._name = parse_function(name)
        self._terms = tuple(terms)

    @property
    def name(self) -> str:
        """Get the name."""
        return self._name

    @property
    def terms(self) -> Sequence[Term]:
        """Get the terms."""
        return self._terms

    @property
    def arity(self) -> int:
        """Get the arity of the function."""
        return len(self.terms)

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "NumericFunction":
        """Instantiate the function with a mapping from variables to terms."""
        # Recurse with instantiate_term so object-function arguments such as
        # (loc-of ?x) are substituted as well
        return NumericFunction(
            self.name,
            *(instantiate_term(term, mapping) for term in self.terms),
        )

    def __call__(self, *terms: Term):
        """Replace terms."""
        assert_(len(terms) == self.arity, "Wrong number of terms.")
        assert_(
            all(
                t1.type_tags == t2.type_tags
                for t1, t2 in zip(self.terms, terms, strict=False)
            ),
            "Wrong types of replacements.",
        )
        return NumericFunction(self.name, *terms)

    def __str__(self) -> str:
        """Get the string."""
        if self.arity == 0:
            return f"({self.name})"
        else:
            return f"({self.name} {' '.join(map(str, self.terms))})"

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        return f"{type(self).__name__}({self.name}, {', '.join(map(str, self.terms))})"

    def __eq__(self, other):
        """Override equal operator."""
        return (
            isinstance(other, NumericFunction)
            and self.name == other.name
            and self.terms == other.terms
        )

    def __hash__(self) -> int:
        """Compute the hash of the object."""
        return hash((self.name, self.terms))

    def __lt__(self, other):
        """Override less than operator."""
        if not isinstance(other, NumericFunction):
            return NotImplemented
        return (self.name, self.terms) < (other.name, other.terms)


@functools.total_ordering
class Undefined:
    """A class for special undefined value for object fluents."""

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "Undefined":
        """Return self; undefined contains no variables."""
        return self

    def __str__(self) -> str:
        """Get the string representation."""
        return Symbols.UNDEFINED.value

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        return "Undefined()"

    def __eq__(self, other) -> bool:
        """Compare with another object."""
        return isinstance(other, Undefined)

    def __hash__(self) -> int:
        """Compute the hash."""
        return hash(Undefined)

    def __lt__(self, other):
        """Compare with another object."""
        if isinstance(other, Undefined):
            return False
        return NotImplemented


@functools.total_ordering
class ObjectFunction(Term):
    """A class for a function term whose value is an object, e.g. (location-of ?p)."""

    def __init__(
        self,
        name: namelike,
        *terms: Term,
        type_tags: Optional[Collection[namelike]] = None,
    ) -> None:
        """Initialize the object function term."""
        super().__init__(name, type_tags=type_tags)
        self._terms = tuple(terms)

    @property
    def terms(self) -> Sequence[Term]:
        """Get the function arguments."""
        return self._terms

    @property
    def arity(self) -> int:
        """Get the function arity."""
        return len(self._terms)

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "ObjectFunction":
        """Instantiate nested terms."""
        return ObjectFunction(
            self.name,
            *(instantiate_term(term, mapping) for term in self.terms),
            type_tags=self.type_tags,
        )

    def __call__(self, *terms: Term) -> "ObjectFunction":
        """Replace the function arguments."""
        assert_(len(terms) == self.arity, "Wrong number of terms.")
        return ObjectFunction(self.name, *terms, type_tags=self.type_tags)

    def __str__(self) -> str:
        """Get the string representation."""
        if self.arity == 0:
            return f"({self.name})"
        return f"({self.name} {' '.join(map(str, self.terms))})"

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        parts = [self.name, *map(repr, self.terms)]
        if self.type_tags:
            parts.append(f"type_tags={sorted(self.type_tags)}")
        return f"{type(self).__name__}({', '.join(parts)})"

    def __eq__(self, other) -> bool:
        """Compare with another object."""
        return (
            isinstance(other, ObjectFunction)
            and self.name == other.name
            and self.terms == other.terms
            and self.type_tags == other.type_tags
        )

    def __hash__(self) -> int:
        """Compute the hash."""
        return hash((ObjectFunction, self.name, self.terms, self.type_tags))

    def __lt__(self, other):
        """Compare with another object."""
        if not isinstance(other, ObjectFunction):
            return NotImplemented
        return (self.name, self.terms, sorted(self.type_tags)) < (
            other.name,
            other.terms,
            sorted(other.type_tags),
        )


@cache_hash
@functools.total_ordering
class NumericValue(FunctionExpression):
    """A class for a numeric value."""

    def __init__(self, value: float) -> None:
        """Init the numeric value object."""
        self._value = value

    @property
    def value(self) -> float:
        """Get the value."""
        return self._value

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "NumericValue":
        """Instantiate the value with a mapping from variables to terms."""
        return self

    def __eq__(self, other):
        """Compare with another object."""
        return isinstance(other, NumericValue) and self.value == other.value

    def __lt__(self, other):
        """Compare with another object."""
        if not isinstance(other, NumericValue):
            return NotImplemented
        return self.value < other.value

    def __hash__(self) -> int:
        """Compute the hash of the object."""
        return hash(self._value)

    def __str__(self) -> str:
        """Get the string representation."""
        return str(self._value)


@cache_hash
@functools.total_ordering
class DurationVariable(FunctionExpression):
    """The special '?duration' variable, used in durative-action numeric expressions."""

    # '?duration' is a singleton-like token: every instance represents the same value.

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "DurationVariable":
        """Instantiate the value with a mapping from variables to terms."""
        return self

    def __str__(self) -> str:
        """Get the string representation."""
        return TemporalSymbols.DURATION_VAR.value

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        return f"{type(self).__name__}()"

    def __eq__(self, other):
        """Compare with another object."""
        return isinstance(other, DurationVariable)

    def __hash__(self) -> int:
        """Compute the hash of the object."""
        return hash(DurationVariable)

    def __lt__(self, other):
        """Compare with another object."""
        if isinstance(other, DurationVariable):
            return False
        return NotImplemented


class BinaryFunction(FunctionExpression):
    """A class for a numeric binary function."""

    SYMBOL: Symbols

    def __init__(self, *operands: FunctionExpression):
        """
        Init a binary operator.

        :param operands: the operands.
        """
        self._operands = operands

    @property
    def operands(self) -> Sequence[FunctionExpression]:
        """Get the operands."""
        return tuple(self._operands)

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "FunctionExpression":
        """Instantiate the formula with a mapping from variables to terms."""
        return type(self)(
            *(cast(FunctionExpression, op.instantiate(mapping)) for op in self.operands)
        )

    def __str__(self) -> str:
        """Get the string representation."""
        return f"({self.SYMBOL.value} {' '.join(map(str, self.operands))})"

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        return f"{type(self).__name__}({repr(self.operands)})"

    def __eq__(self, other):
        """Compare with another object."""
        return isinstance(other, type(self)) and self.operands == other.operands

    def __hash__(self) -> int:
        """Compute the hash of the object."""
        return hash((type(self), self.operands))


class Metric(Atomic):
    """A class for the metric function in PDDL."""

    MINIMIZE = Symbols.MINIMIZE.value
    MAXIMIZE = Symbols.MAXIMIZE.value

    def __init__(self, expression: FunctionExpression, optimization: str = MINIMIZE):
        """
        Initialize the metric.

        :param expression: functions to minimize or maximize.
        :param optimization: whether to minimize or maximize the function.
        """
        self._expression = expression
        self._optimization = optimization
        self._validate()

    @property
    def expression(self) -> FunctionExpression:
        """Get the functions."""
        return self._expression

    @property
    def optimization(self) -> str:
        """Get the optimization."""
        return self._optimization

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "Metric":
        """Instantiate the metric with a mapping from variables to terms."""
        # metric should never be instantiated
        return self

    def _validate(self):
        """Validate the metric."""
        assert_(
            self.optimization in {self.MAXIMIZE, self.MINIMIZE},
            "Optimization metric not recognized.",
        )

    def __str__(self) -> str:
        """Get the string representation."""
        return f"{self.optimization} {self.expression}"

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        return f"{type(self).__name__}({self.expression}, {self.optimization})"  # type: ignore

    def __eq__(self, other):
        """Override equal operator."""
        return (
            isinstance(other, Metric)
            and self.expression == other.expression
            and self.optimization == other.optimization
        )

    def __hash__(self):
        """Get the hash of a Metric."""
        return hash((self.expression, self.optimization))


class EqualTo(BinaryFunction, metaclass=BinaryOpMetaclass):
    """Equal to operator."""

    SYMBOL = Symbols.EQUAL


class LesserThan(BinaryFunction):
    """Lesser than operator."""

    SYMBOL = Symbols.LESSER


class LesserEqualThan(BinaryFunction):
    """Lesser or equal than operator."""

    SYMBOL = Symbols.LESSER_EQUAL


class GreaterThan(BinaryFunction):
    """Greater than operator."""

    SYMBOL = Symbols.GREATER


class GreaterEqualThan(BinaryFunction):
    """Greater or equal than operator."""

    SYMBOL = Symbols.GREATER_EQUAL


class Assign(BinaryFunction):
    """Assign operator."""

    SYMBOL = Symbols.ASSIGN

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Assign operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


@functools.total_ordering
class ObjectAssign(Atomic):
    """Object-fluent assignment: (assign (f ...) value)."""

    SYMBOL = Symbols.ASSIGN

    def __init__(self, function: ObjectFunction, value: Union[Term, Undefined]):
        """Initialize the object assignment."""
        self._function = function
        self._value = value

    @property
    def function(self) -> ObjectFunction:
        """Get the assigned object function."""
        return self._function

    @property
    def value(self) -> Union[Term, Undefined]:
        """Get the assigned value."""
        return self._value

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "ObjectAssign":
        """Instantiate the function and its value."""
        function = cast(ObjectFunction, self.function.instantiate(mapping))
        value: Union[Term, Undefined]
        if isinstance(self.value, Undefined):
            value = self.value
        else:
            value = instantiate_term(self.value, mapping)
        return ObjectAssign(function, value)

    def __str__(self) -> str:
        """Get the string representation."""
        return f"({self.SYMBOL.value} {self.function} {self.value})"

    def __repr__(self) -> str:
        """Get the unambiguous string representation."""
        return f"{type(self).__name__}({repr(self.function)}, {repr(self.value)})"

    def __eq__(self, other) -> bool:
        """Compare with another object."""
        return (
            isinstance(other, ObjectAssign)
            and self.function == other.function
            and self.value == other.value
        )

    def __hash__(self) -> int:
        """Compute the hash."""
        return hash((ObjectAssign, self.function, self.value))

    def __lt__(self, other):
        """Compare with another object."""
        if not isinstance(other, ObjectAssign):
            return NotImplemented
        return (str(self.function), str(self.value)) < (
            str(other.function),
            str(other.value),
        )


class ScaleUp(BinaryFunction):
    """Scale-Up operator."""

    SYMBOL = Symbols.SCALE_UP

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Scale-Up operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class ScaleDown(BinaryFunction):
    """Scale-Down operator."""

    SYMBOL = Symbols.SCALE_DOWN

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Scale-Down operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class Increase(BinaryFunction):
    """Increase operator."""

    SYMBOL = Symbols.INCREASE

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Increase operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class Decrease(BinaryFunction):
    """Decrease operator."""

    SYMBOL = Symbols.DECREASE

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Decrease operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class UnaryMinus(FunctionExpression):
    """Unary Minus operator: (- <f_exp>)."""

    SYMBOL = Symbols.MINUS

    def __init__(self, operand: FunctionExpression):
        """Initialize UnaryMinus operator with exactly one operand."""
        self._operand = operand

    @property
    def operand(self) -> FunctionExpression:
        """Get the operand."""
        return self._operand

    def instantiate(self, mapping: Mapping[Variable, Term]) -> "UnaryMinus":
        """Instantiate the formula with a mapping from variables to terms."""
        return UnaryMinus(cast(FunctionExpression, self.operand.instantiate(mapping)))

    def __str__(self) -> str:
        """Get the string representation."""
        return f"({self.SYMBOL.value} {self.operand})"

    def __repr__(self) -> str:
        """Get an unambiguous string representation."""
        return f"{type(self).__name__}({repr(self.operand)})"

    def __eq__(self, other):
        """Compare with another object."""
        return isinstance(other, UnaryMinus) and self.operand == other.operand

    def __hash__(self) -> int:
        """Compute the hash of the object."""
        return hash((type(self), self.operand))


class Minus(BinaryFunction, metaclass=BinaryOpMetaclass):
    """Minus operator."""

    SYMBOL = Symbols.MINUS

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Minus operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class Plus(BinaryFunction, metaclass=BinaryOpMetaclass):
    """Plus operator."""

    SYMBOL = Symbols.PLUS

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Plus operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class Times(BinaryFunction, metaclass=BinaryOpMetaclass):
    """Times operator."""

    SYMBOL = Symbols.TIMES

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Times operator.

        :param operands: the operands.
        """
        super().__init__(*operands)


class Divide(BinaryFunction, metaclass=BinaryOpMetaclass):
    """Divide operator."""

    SYMBOL = Symbols.DIVIDE

    def __init__(self, *operands: FunctionExpression):
        """
        Initialize the Divide operator.

        :param operands: the operands.
        """
        super().__init__(*operands)
