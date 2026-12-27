import re
import subprocess
import sys
from datetime import datetime
from pathlib import Path
from typing import Optional


def _get_git_config(key: str) -> Optional[str]:
    try:
        return subprocess.check_output(
            ["git", "config", key],
            stderr=subprocess.DEVNULL,
            text=True,
            timeout=2,
        ).strip()
    except (subprocess.CalledProcessError, subprocess.TimeoutExpired, FileNotFoundError):
        return None


def get_git_user_info() -> tuple[str, str]:
    """获取 Git 配置的用户名和邮箱。"""
    name = _get_git_config("user.name") or "Unknown User"
    email = _get_git_config("user.email") or "no-email@example.com"

    if name == "Unknown User":
        print("Warning: Git user config not found, using fallback values")

    return name, email


def update_timestamp(file_path: str) -> bool:
    """更新文件头部的 Last Modified / Modified By 两行，内容无变化时不写回。"""
    try:
        path = Path(file_path)
        if not path.is_file():
            raise FileNotFoundError(f"{file_path} is not a valid file")

        current_time = datetime.now().strftime("%Y-%m-%d %H:%M:%S")
        user_name, user_email = get_git_user_info()
        modified_by = f"{user_name} <{user_email}>"

        content = path.read_text(encoding="utf-8")
        updated = []
        changed = False
        for line in content.splitlines(keepends=True):
            new_line = line
            if "Last Modified:" in line:
                new_line = re.sub(r"\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}", current_time, line)
            elif "Modified   By:" in line:
                new_line = re.sub(r"(Modified   By:  ).*", rf"\g<1>{modified_by}", line)
            if new_line != line:
                changed = True
            updated.append(new_line)

        if not changed:
            return True

        path.write_text("".join(updated), encoding="utf-8")
        return True

    except Exception as e:
        print(f"Error updating file: {str(e)}")
        return False


def main() -> None:
    if len(sys.argv) < 2:
        print("Usage: python update_timestamp.py <file_path>")
        sys.exit(1)

    target_file = sys.argv[1]
    if update_timestamp(target_file):
        print(f"Successfully updated timestamp in {target_file}")
    else:
        sys.exit(1)


if __name__ == "__main__":
    main()
