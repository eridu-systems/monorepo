# Writes a font of what a checkbox shows ("Hekhal.Internal.Dent"): the dent is the box, so that the sign for an empty one is blank, and that for a ticked one is a drop in its middle.
import math
import sys

from fontTools.fontBuilder import FontBuilder
from fontTools.pens.ttGlyphPen import TTGlyphPen


def drop(across, up, radius):
    pen = TTGlyphPen(None)
    # sixteen curves, whose ends are on the circle halfway between the points that they bend at
    reach = radius / math.cos(math.pi / 16)
    pen.qCurveTo(*[(round(across + reach * math.cos(-step * math.pi / 8)), round(up + reach * math.sin(-step * math.pi / 8))) for step in range(16)], None)
    pen.closePath()
    return pen.glyph()


blank = TTGlyphPen(None).glyph()
font = FontBuilder(1000, isTTF=True)
font.setupGlyphOrder([".notdef", "empty", "ticked"])
font.setupCharacterMap({0x2610: "empty", 0x2611: "ticked"})
font.setupGlyf({".notdef": blank, "empty": blank, "ticked": drop(250, 360, 240)})
font.setupHorizontalMetrics({".notdef": (500, 0), "empty": (500, 0), "ticked": (500, 10)})
font.setupHorizontalHeader(ascent=800, descent=-200)
font.setupNameTable({"familyName": "Hekhal Marks", "styleName": "Regular"})
font.setupOS2(sTypoAscender=800, sTypoDescender=-200, usWinAscent=800, usWinDescent=200)
font.setupPost()
font.save(sys.argv[1])
