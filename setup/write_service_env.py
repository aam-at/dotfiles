#!/usr/bin/env python3
"""Write ~/.bash_env, the EnvironmentFile read by the systemd user units.

Only variables exported by general/env and the session variables named below are
written, so secrets exported in the calling shell never reach the disk. Add a
name here when a service needs another variable.
"""

import os
import re
import shlex
import tempfile
from pathlib import Path

REPO = Path(__file__).resolve().parent.parent
TARGET = Path.home() / ".bash_env"

SESSION_NAMES = {
    "COLORTERM",
    "DBUS_SESSION_BUS_ADDRESS",
    "DISPLAY",
    "DOTFILES",
    "GNUPGHOME",
    "HOME",
    "HYPRLAND_INSTANCE_SIGNATURE",
    "INFOPATH",
    "LANG",
    "LANGUAGE",
    "LOGNAME",
    "MANPATH",
    "MOZ_ENABLE_WAYLAND",
    "NIRI_SOCKET",
    "PYENV_ROOT",
    "PYTHONPATH",
    "SHELL",
    "SSH_AUTH_SOCK",
    "TERM",
    "TERMINFO",
    "TERMINFO_DIRS",
    "TZ",
    "USER",
    "WAYLAND_DISPLAY",
    "XAUTHORITY",
    "XMODIFIERS",
}
SESSION_PREFIXES = ("GDK_", "GTK_", "LC_", "QT_", "XCURSOR_", "XDG_")


def main() -> None:
    env_file = (REPO / "general/env").read_text()
    names = SESSION_NAMES | set(re.findall(r"^export (\w+)=", env_file, re.MULTILINE))
    lines = [
        f"{name}={shlex.quote(value)}\n"
        for name, value in sorted(os.environ.items())
        if name in names or name.startswith(SESSION_PREFIXES)
    ]
    # mkstemp creates the file with mode 600; renaming it also replaces an older
    # world-readable copy.
    fd, temporary = tempfile.mkstemp(dir=TARGET.parent, prefix=".bash_env.")
    with os.fdopen(fd, "w") as file:
        file.writelines(lines)
    Path(temporary).replace(TARGET)


if __name__ == "__main__":
    main()
