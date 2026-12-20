import os

import pytest


@pytest.fixture(autouse=True)
def clean_git_env(monkeypatch):
    """The pre-commit hook runs the tests with GIT_INDEX_FILE and friends
    set for the dotfiles repo (`git commit -a` points it at a temporary
    index); git commands in the tests' own repos must not see them."""
    for name in [n for n in os.environ if n.startswith("GIT_")]:
        monkeypatch.delenv(name)
