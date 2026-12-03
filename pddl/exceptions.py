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

"""Custom Exception classes."""

_REQUIREMENT_ALTERNATIVES = {
    ":numeric-fluents": (":fluents",),
    ":object-fluents": (":fluents",),
    ":universal-precondition": (":quantified-precondition",),
    ":existential-precondition": (":quantified-precondition",),
}


class PDDLError(Exception):
    """Base class for PDDL error."""


class PDDLValidationError(PDDLError):
    """Raised for PDDL error regarding validation of PDDL data structures."""


class PDDLParsingError(PDDLError):
    """Raised for PDDL parsing error."""

    def __init__(self, message: str = "Parsing Error"):
        """Initialize the PDDL parsing error exception."""
        self.message = message
        super().__init__(self.message)


class PDDLMissingRequirementError(PDDLParsingError):
    """Raised for PDDL missing requirement error."""

    def __init__(self, requirement: "Requirements"):  # type: ignore # noqa: F821
        """Initialize the PDDL missing requirement error exception."""
        self.requirement = requirement
        self.message = "Missing PDDL requirement"
        super().__init__(self.message)

    def __str__(self):
        """Get the string representation."""
        requirement = str(self.requirement)
        message = f"{self.message}, {self.requirement} not found."

        # Suggest alt :requirements (e.g., :fluents for :object/numeric-fluents)
        alternatives = _REQUIREMENT_ALTERNATIVES.get(requirement, ())
        if alternatives:
            choices = ", ".join((requirement, *alternatives))
            message += f" Add one of: [{choices}]."

        return message
