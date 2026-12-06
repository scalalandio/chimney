import os
import re
import subprocess


def _with_int_key_aliases(mapping):
    """mkdocs parsed YAML keys like `2_13` or `3` as integers (YAML 1.1), and Jinja renders
    `{{ scala.2_13 }}` as the subscript `scala[213]`. TOML keys are always strings, so expose
    the integer aliases alongside the string keys to keep the macros working unchanged."""
    if not isinstance(mapping, dict):
        return mapping
    aliased = dict(mapping)
    for key, value in mapping.items():
        if isinstance(key, str) and key.replace('_', '').isdigit():
            aliased[int(key.replace('_', ''))] = value
    return aliased


def define_env(env):

    chimney_version_string = ''
    """
    Start by attempting to read git describe --tags
    """
    if not chimney_version_string:
        try:
            chimney_version_string = subprocess.run(
                ['git', 'describe', '--tags'], capture_output=True, text=True, check=True
            ).stdout.strip()
        except Exception:
            chimney_version_string = ''
    """
    If that fails then fall back on the CI_LATEST_TAG env var passed manually to the build environment
    """
    if not chimney_version_string:
        try:
            chimney_version_string = env.conf['extra']['local']['tag']
        except (KeyError, TypeError):
            chimney_version_string = ''
    if not chimney_version_string:
        chimney_version_string = os.environ.get('CI_LATEST_TAG', '')
    """
    Finally fall back on something :/
    """
    if not chimney_version_string:
        chimney_version_string = 'chimney_version'
    """
    If git describe tells us that this is NOT a git tag but git tag + some offset, we need to add -SNAPSHOT to match sbt
    """
    if re.compile('.+-[0-9]+-g[0-9a-z]{8}').match(chimney_version_string):
        chimney_version_string = chimney_version_string[0:-1] + '-SNAPSHOT'
    elif re.compile('.+-[0-9]+-[0-9a-z]{8}').match(chimney_version_string):
        chimney_version_string = chimney_version_string + '-SNAPSHOT'

    # expose extra variables (scala, libraries, ...) with integer key aliases, see above
    extra = env.variables.get('extra') or {}
    for name, value in extra.items():
        if isinstance(value, dict):
            env.variables[name] = _with_int_key_aliases(value)

    @env.macro
    def chimney_version():
        return chimney_version_string
