from pathlib import Path
import re

ROOT = Path(r"G:\My Drive\PHD\05-Projetos\260319-Gabi-RevSist\papers\papers-selected")

pattern = re.compile(r"^(a)(\d+)(.*)$", re.IGNORECASE)

# percorre recursivamente todas as pastas
for path in sorted(ROOT.rglob("*"), reverse=True):

    if not path.exists():
        continue

    m = pattern.match(path.name)

    if m:
        prefix = m.group(1)      # a
        number = m.group(2)      # 1, 30, 101...
        suffix = m.group(3)      # .pdf, -ms-1.pdf, etc

        new_name = f"{prefix}{int(number):03d}{suffix}"

        if new_name != path.name:

            new_path = path.with_name(new_name)

            print(f"{path.name} -> {new_name}")

            path.rename(new_path)

print("Concluído.")