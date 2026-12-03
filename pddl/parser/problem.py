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

"""Implementation of the PDDL problem parser."""

from typing import Any, Dict, Optional

from lark import ParseError, Transformer

from pddl.core import Domain, Problem
from pddl.custom_types import name
from pddl.exceptions import PDDLParsingError
from pddl.helpers.base import assert_
from pddl.logic.base import Not
from pddl.logic.functions import (
    Divide,
    Metric,
    Minus,
    NumericFunction,
    NumericValue,
    ObjectFunction,
    Plus,
    Times,
    UnaryMinus,
)
from pddl.logic.predicates import EqualTo, Predicate
from pddl.logic.temporal import TimedInitialLiteral
from pddl.logic.terms import Constant
from pddl.parser.base import BaseParser
from pddl.parser.domain import DomainTransformer
from pddl.parser.symbols import Symbols
from pddl.requirements import Requirements


class ProblemTransformer(Transformer[Any, Problem]):
    """Problem Transformer."""

    def __init__(self, domain: Optional[Domain] = None) -> None:
        """Initialize the problem transformer."""
        super().__init__()

        # A supplied Domain provides symbol-resolution context for overloaded
        # numeric/object constructs. The domain is not attached to the resulting
        # Problem; call Problem.check(domain) for validation.
        self._domain_transformer = DomainTransformer(
            enforce_requirements=domain is not None
        )
        self._domain_constants: Dict[str, Constant] = {}
        if domain is not None:
            self._domain_constants = {c.name: c for c in domain.constants}
            self._domain_transformer.set_functions(
                {f.name: f for f in domain.functions}
            )
            self._domain_transformer.set_constants(self._domain_constants)
            self._domain_transformer.set_requirements(domain.requirements)
        self._objects_by_name: Dict[str, Constant] = {}

    def start(self, args):
        """Process the rule 'start'."""
        return args[0]

    def problem(self, args):
        """Process the 'problem' rule."""
        args = [arg for arg in args if arg is not None]
        assert_(
            (args[0].value + args[1].value + args[-1].value == "(define)"),
            "Problem should start with '(define' and close with ')'",
        )
        return Problem(**dict(args[2:-1]))

    def problem_def(self, args):
        """Process the 'problem_def' rule."""
        return "name", args[2]

    def problem_domain(self, args):
        """Process the 'problem_domain' rule."""
        # Parser and transformer may be reused for several problems
        self._domain_transformer.set_constants(self._domain_constants)
        self._objects_by_name = {}
        return "domain_name", args[2]

    def requirements(self, args):
        """Process the 'requirements' rule."""
        return "requirements", {Requirements(r[1:]) for r in args[2:-1]}

    def objects(self, args):
        """Process the 'objects' rule."""
        object_names = args[2]
        self._objects_by_name = {
            name: Constant(name, type_tag=type_) for name, type_ in object_names.items()
        }

        # Problem objects are terms. Expose the domain constants and
        # the current problem objects to the resolver
        self._domain_transformer.set_constants(
            {**self._domain_constants, **self._objects_by_name}
        )
        return "objects", list(self._objects_by_name.values())

    def typed_list_name(self, args):
        """
        Process the 'typed_list_name' rule.

        Return a dictionary with as keys the names and as value a set of types for each name.

        :param args: the argument of this grammar rule
        :return: a typed list (name)
        """
        return self._domain_transformer.typed_list_name(args)

    def domain__type_def(self, names):
        """Process a domain type def."""
        assert_(len(names) == 1)
        return str(names[0])

    def init(self, args):
        """Process the 'init' rule."""
        flat_args = [
            item
            for sublist in args[2:-1]
            for item in (sublist if isinstance(sublist, list) else [sublist])
        ]
        return "init", flat_args

    def init_el(self, args):
        """Process the 'init_el' rule."""
        if len(args) == 1:
            return args[0]
        if args[1] == Symbols.EQUAL.value:
            return self._domain_transformer._resolver.resolve_init(args[2], args[3])
        # '(at <time> <interval>)' is a timed initial literal.
        number = args[2]
        time = float(number) if "." in number else int(number)
        return TimedInitialLiteral(time, args[3])

    def literal_name(self, args):
        """Process the 'literal_name' rule."""
        if len(args) == 1:
            return args[0]
        elif args[1] == Symbols.NOT.value:
            return Not(args[2])
        else:
            raise ParseError

    def basic_function_term(self, args):
        """Process a function term on the left of an :init equality."""
        if len(args) == 1:
            function_name = args[0]
            terms = ()
        else:
            function_name = args[1]
            terms = tuple(
                self._domain_transformer._constants_by_name.get(
                    name(x), Constant(name(x))
                )
                for x in args[2:-1]
            )

        declaration = self._domain_transformer._functions_by_name.get(
            name(function_name)
        )
        # NOTE: this rule is also used for metric expressions, where special
        # symbols such as total-time are not declared in :functions. Leave
        # undeclared names permissive here; resolve_init does the strict check.
        if isinstance(declaration, ObjectFunction):
            return ObjectFunction(
                function_name, *terms, type_tags=declaration.type_tags
            )
        return NumericFunction(function_name, *terms)

    def goal(self, args):
        """Process the 'goal' rule."""
        return "goal", args[2]

    def gd(self, args):
        """Process the 'gd_name' rule."""
        result = self._domain_transformer.gd(args)
        return result

    def atomic_formula_name(self, args):
        """Process the 'atomic_formula_name' rule."""
        if args[1] == Symbols.EQUAL.value:  # pragma: no cover
            obj1 = self._objects_by_name.get(name(args[1]))
            obj2 = self._objects_by_name.get(name(args[2]))
            return EqualTo(obj1, obj2)
        else:
            p_name = args[1]
            terms = [
                (
                    Constant(str(_term_name))
                    if self._objects_by_name.get(name(_term_name)) is None
                    else self._objects_by_name.get(name(_term_name))
                )
                for _term_name in args[2:-1]
            ]
            return Predicate(p_name, *terms)

    def num_literal(self, args):
        """Process the 'num_literal' rule."""
        return self._domain_transformer.num_literal(args)

    def f_exp(self, args):
        """Process the 'f_exp' rule."""
        return self._domain_transformer.f_exp(args)

    def f_head(self, args):
        """Process the 'f_head' rule."""
        return self._domain_transformer.f_head(args)

    def function_application(self, args):
        """Process a function application via the shared resolver."""
        return self._domain_transformer.function_application(args)

    def value(self, args):
        """Process a generic value used by equality operands."""
        return self._domain_transformer.value(args)

    def metric_spec(self, args):
        """Process the 'metric_spec' rule."""
        if args[2] == Symbols.MINIMIZE.value:
            return "metric", Metric(args[3], args[2])
        elif args[2] == Symbols.MAXIMIZE.value:
            return "metric", Metric(args[3], args[2])
        else:
            raise PDDLParsingError(f"Unknown metric operator: {args[2]}")

    def metric_f_exp(self, args):
        """Process the 'metric_f_exp' rule."""
        if len(args) == 1:
            value = args[0]
            # Object-valued functions cannot be in metric expressions
            if isinstance(value, ObjectFunction):
                raise PDDLParsingError(
                    "Object fluent cannot be used in a metric expression."
                )
            if isinstance(value, NumericFunction):
                return value
            # NUMBER arrives as a Lark token. Reuse num_literal so
            # NumericValue stores an int/float rather than a token
            if isinstance(value, str):
                value = self._domain_transformer.num_literal([value])
            return NumericValue(value)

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

    def atomic_formula_term(self, args):
        """Parse an atomic formula term."""
        return self._domain_transformer.atomic_formula_term(args)

    def equality(self, args):
        """Process an equality comparison."""
        return self._domain_transformer.equality(args)

    def constant(self, args):
        """Process the 'constant' rule."""
        assert_(len(args) == 1, "Unexpected parsing error.")
        return Constant(args[0])


class ProblemParser(BaseParser[Problem]):
    """PDDL problem parser class."""

    start_symbol = "problem"
    transformer_cls = ProblemTransformer

    def __init__(self, domain: Optional[Domain] = None, *args, **kwargs) -> None:
        """Must be set before BaseParser.__init__ calls _make_transformer()."""
        if domain is not None and not isinstance(domain, Domain):
            raise TypeError("domain must be a Domain instance or None")

        self._domain = domain
        super().__init__(*args, **kwargs)

    def _make_transformer(self) -> ProblemTransformer:
        """Pass the optional domain into the transformer as Gamma."""
        return self.transformer_cls(domain=self._domain)
