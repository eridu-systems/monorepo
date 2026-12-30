# Cuts a variable Libre Franklin into static faces: TrueType in one directory, and WOFF2 with its stylesheet, libre-franklin.css, in the other.
# Each named weight is cut where it is, but for Regular, which is REGULAR.
import pathlib
import sys

from fontTools.ttLib import TTFont
from fontTools.varLib import instancer
from fontTools.varLib.instancer import names

REGULAR = 450

desktop, web = map(pathlib.Path, sys.argv[1:3])
rules = []
for source in sys.argv[3:]:
    for instance in TTFont(source)["fvar"].instances:
        font = TTFont(source)
        weight = int(instance.coordinates["wght"])
        # named for the weight that programs ask for, which the cut would otherwise rename
        names.updateNameTable(font, {"wght": weight})
        instancer.instantiateVariableFont(
            font,
            {"wght": REGULAR if weight == 400 else weight},
            inplace=True,
            overlap=instancer.OverlapMode.REMOVE,
        )
        font["OS/2"].usWeightClass = weight
        instancer.setRibbiBits(font)
        name = font["name"].getDebugName(6)
        font.save(desktop / f"{name}.ttf")
        font.flavor = "woff2"
        font.save(web / f"{name}.woff2")
        style = "italic" if font["post"].italicAngle else "normal"
        rules.append(
            f'@font-face {{ font-family: "Libre Franklin"; font-weight: {weight}; font-style: {style}; '
            f'font-display: swap; src: url("{name}.woff2") format("woff2"); }}\n'
        )
(web / "libre-franklin.css").write_text("".join(rules))
