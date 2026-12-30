# Makes a TrueType of a TX-02 Data woff2, its line height and arrowright fixed.
# It decompresses it, converts its CFF outlines, tightens the line height and
# replaces the Regular's arrowright, whose
# outline is drawn mostly over the cell to its left, with arrowleft mirrored.
# The bounds check makes a fixed upstream file fail the build, so this patch
# goes away instead of overwriting a good glyph.
import io
import sys

from fontTools.pens.boundsPen import BoundsPen
from fontTools.pens.cu2quPen import Cu2QuPen
from fontTools.pens.reverseContourPen import ReverseContourPen
from fontTools.pens.t2CharStringPen import T2CharStringPen
from fontTools.pens.transformPen import TransformPen
from fontTools.pens.ttGlyphPen import TTGlyphPen
from fontTools.ttLib import TTFont, newTable

src, dst = sys.argv[1:]
font = TTFont(src)
font.flavor = None

if font["name"].getDebugName(2) == "Regular":
    glyphs = font.getGlyphSet()
    advance, _ = font["hmtx"]["arrowright"]

    bounds = BoundsPen(glyphs)
    glyphs["arrowright"].draw(bounds)
    xMin, _, xMax, _ = bounds.bounds
    assert xMin < 0 or xMax > advance, "arrowright is in bounds; drop this patch"

    charStrings = font["CFF "].cff.topDictIndex[0].CharStrings
    left = charStrings["arrowleft"]
    pen = T2CharStringPen(advance, glyphs)
    glyphs["arrowleft"].draw(TransformPen(ReverseContourPen(pen), (-1, 0, 0, 1, advance, 0)))
    charStrings["arrowright"] = pen.getCharString(
        private=left.private, globalSubrs=left.globalSubrs
    )

# TX-02's 1.2em line is loose. The cut comes off the ascender, so the baseline
# stays put relative to the bottom of the line; hhea and typo metrics both get
# it, since renderers differ in which they read.
LINE_HEIGHT = 1.06
hhea, os2 = font["hhea"], font["OS/2"]
hhea.ascent = os2.sTypoAscender = (
    round(LINE_HEIGHT * font["head"].unitsPerEm) + os2.sTypoDescender - os2.sTypoLineGap
)

# a charstring is only read back the way it will be stored once it is compiled
buffer = io.BytesIO()
font.save(buffer)
font = TTFont(buffer)

glyphOrder = font.getGlyphOrder()
glyphs = font.getGlyphSet()
glyf = newTable("glyf")
glyf.glyphOrder = glyphOrder
glyf.glyphs = {}
for name in glyphOrder:
    pen = TTGlyphPen(glyphs)
    # CFF winds outer contours anticlockwise, TrueType clockwise
    glyphs[name].draw(Cu2QuPen(pen, max_err=1.0, reverse_direction=True))
    glyph = pen.glyph()
    glyf[name] = glyph
    # TrueType places an outline by its side bearing, which CFF ignores
    glyph.recalcBounds(glyf)
    advance, _ = font["hmtx"][name]
    font["hmtx"][name] = (advance, glyph.xMin if glyph.numberOfContours else 0)

del font["CFF "]
font["glyf"] = glyf
font["loca"] = newTable("loca")
font["head"].glyphDataFormat = 0
font.sfntVersion = "\0\1\0\0"

maxp = font["maxp"]
maxp.tableVersion = 0x00010000
maxp.maxZones = 1
maxp.maxTwilightPoints = 0
maxp.maxStorage = 0
maxp.maxFunctionDefs = 0
maxp.maxInstructionDefs = 0
maxp.maxStackElements = 0
maxp.maxSizeOfInstructions = 0
maxp.maxComponentElements = 0

post = font["post"]
post.formatType = 2.0
post.extraNames = []
post.mapping = {}
post.glyphOrder = glyphOrder

font.save(dst)
