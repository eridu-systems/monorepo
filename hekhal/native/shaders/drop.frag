#version 450

// A drop over the page, which is finished under it. Its height is a smooth field, so that its surface has no crease anywhere, under one light.

layout(location = 0) in vec4 tint;
layout(location = 1) in vec2 uv;
layout(location = 0) out vec4 result;

layout(set = 2, binding = 0) uniform sampler2D page;
// how much of the drop is at each cell, and that times each of: its blur, how far down its body the cell is, from 0 to 1, and the height of that
// or, for FIELD, the numbers of the parts
layout(set = 2, binding = 1) uniform sampler2D cells;

layout(set = 3, binding = 0) uniform Body {
    vec4 light; // a place, in pixels
    vec2 size;  // of the page
    vec2 start; // of the cells
    float cell; // the side of one
    float density;
    int material;
    float dark; // what a dent is in, if 1
    ivec2 count;
};

// as Hekhal.Native.Window has them
const int MERCURY = 0, PEWTER = 1, GLASS = 2, WRITTEN = 4, INK = 5, DENT = 6, SHADOW = 7, FIELD = 8;

vec4 cellAt(ivec2 at) {
    return at.x < 0 || at.y < 0 || at.x >= count.x || at.y >= count.y ? vec4(0) : texelFetch(cells, at, 0);
}

// The weights of a cubic B-spline, and of its slope.
vec4 weights(float t) { return vec4((1 - t) * (1 - t) * (1 - t), 3 * t * t * t - 6 * t * t + 4, 3 * t * (1 + t - t * t) + 1, t * t * t) / 6; }
vec4 slopes(float t) { return vec4(-(1 - t) * (1 - t), 3 * t * t - 4 * t, 1 + 2 * t - 3 * t * t, t * t) / 2; }

// How much of the drop is at a place, its slope, how blurred it is there, how far down its body it is, and the height of that.
struct Field { float much; vec2 slope; float blur, down, height; };

Field field(vec2 at) {
    vec2 place = (at - start) / cell - 0.5;
    ivec2 first = ivec2(floor(place));
    vec2 t = place - vec2(first);
    vec4 across = weights(t.x), down = weights(t.y), acrossSlope = slopes(t.x), downSlope = slopes(t.y), total = vec4(0);
    vec2 slope = vec2(0);
    for (int y = 0; y < 4; y++)
        for (int x = 0; x < 4; x++) {
            vec4 here = cellAt(first + ivec2(x - 1, y - 1));
            total += here * across[x] * down[y];
            slope += here.x * vec2(acrossSlope[x] * down[y], across[x] * downSlope[y]) / cell;
        }
    // where there is as good as none of it, any will do
    vec3 of = total.x > 0.0004 ? total.yzw / total.x : vec3(5 * density, 0, 20 * density);
    return Field(total.x, slope, of.x, of.y, of.z);
}

// The page around a place, evenly over a disc.
vec3 around(vec2 at, float radius, int samples) {
    vec3 seen = vec3(0);
    for (int index = 0; index < samples; index++) seen += texture(page, (at + sqrt((index + 0.5) / samples) * radius * vec2(cos(index * 2.39996), sin(index * 2.39996))) / size).rgb / samples;
    return seen;
}

// How dark the page is around a place, from 0 to 1, whatever is written there.
float darkness(vec2 at) {
    return 1 - smoothstep(0.4, 0.7, dot(around(at, 11 * density, 48), vec3(0.3, 0.6, 0.1)));
}

// Chrome: the upper half of a body shows what is above it, up to a horizon, under which the ground gets lighter again.
struct Chrome { vec3 sky, ground; float above, deep; };

Chrome chrome(vec2 at, Field here, vec2 leaning, float depth, float softness) {
    float up = here.down * here.height, down = here.height - up;
    // as a round surface does, it shows what is further away the further in it is
    vec2 into = clamp(vec2(up, down) / (0.5 * here.height), 0, 1);
    vec2 far = min(4 * density + 2.9 * here.height / 2 * into * into, 90 * density);
    float aside = 1.2 * leaning.x * clamp(1 - depth / (9 * density), 0, 1);
    // a horizon through many rows would make two boxes of one, so the higher a body is, the more its halves go over into each other
    float tall = smoothstep(40 * density, 120 * density, here.height);
    return Chrome(
        around(at - vec2(0, up) + vec2(aside, -1) * far.x, 2 * density + 0.42 * far.x, 96),
        around(at + vec2(0, down) + vec2(aside, 1) * far.y, 2 * density + 0.42 * far.y, 24),
        smoothstep(-0.5, 0.5, (0.5 * here.height - up) / mix(softness, 0.9 * here.height, tall)),
        mix(smoothstep(0, max(7 * density, 0.25 * here.height), up - 0.5 * here.height), 1, tall));
}

// Dark, so that what is written on it in white can be read.
vec3 mercury(Chrome seen, float down, float glint) {
    vec3 sky = mix(vec3(0.10), 0.39 * seen.sky, 0.85);
    vec3 ground = mix(0.055, 0.215, seen.deep) * (0.75 + 0.25 * seen.ground) * mix(1, 0.55, smoothstep(0.05, 0.9, down));
    return mix(mix(ground, sky, seen.above), vec3(0.88), glint);
}

// Bright, for black, which it mirrors only faintly, so that what is written on it in black can be read.
vec3 pewter(Chrome seen, float down, float glint) {
    vec3 sky = 0.80 + 0.14 * seen.sky;
    vec3 ground = mix(0.63, 0.82, seen.deep) * (0.94 + 0.06 * seen.ground) * mix(1, 0.78, smoothstep(0.05, 0.95, down));
    return mix(mix(ground, sky, seen.above), vec3(0.98), glint) * vec3(0.975, 1.0, 1.025);
}

// What is seen through it takes its colour, and the light goes over that.
vec3 glass(vec2 at, vec2 bend, vec3 normal, vec3 to, float depth, Chrome mirror) {
    const vec3 through = vec3(0.905, 0.932, 0.938);
    // each colour is bent a little more than the one before
    vec3 seen = vec3(texture(page, (at - 0.96 * bend) / size).r, texture(page, (at - bend) / size).g, texture(page, (at - 1.04 * bend) / size).b);
    float lean = dot(normal.xy, normal.xy);
    vec3 clear = seen * mix(through, through * through, lean) + 0.15 * darkness(at) * through;
    // it mirrors as metal does, but faintly, and more at its rim
    float faint = mix(0.17, 0.6, clamp(1 - depth / (6 * density), 0, 1));
    clear = mix(clear, mirror.sky, faint * mirror.above);
    clear *= 1 - faint * (1 - mirror.above) * (1 - mirror.deep) * 0.8;
    // light is only on the rim, off what is written
    float lit = 1 - smoothstep(1.5 * density, 3.5 * density, depth);
    // the far side gathers the light that went through
    clear = mix(clear, mix(through, vec3(1), 0.6), 0.75 * lit * smoothstep(0.25, 0.8, -dot(normal.xy, to.xy)));
    float shine = max(0, dot(normal, normalize(2.4 * to + vec3(0, 0, 1))));
    return mix(clear, vec3(1), lit * (0.14 * smoothstep(0.75, 0.93, shine) + 0.55 * smoothstep(0.955, 0.985, shine)));
}

// Living ink, in the colour that it will be. On the page is half of how much of it there is, and that times how much alive it is, how much it is on its way, and how alive it is if it is loose.
// What is alive is round, shines, casts a shadow, and what is loose runs together with what is near it, the more so on its way. A letter that goes whole keeps its form.
vec4 ink(vec2 at) {
    vec4 near = vec4(0), far = vec4(0);
    vec2 nearSlope = vec2(0), farSlope = vec2(0);
    float apart = max(1, 0.6 * density), narrow = 0.5 / (0.3 * density * density), wide = 0.5 / (1.1 * density * density), nears = 0, fars = 0, unders = 0, under = 0;
    int reach = int(ceil(2.8 * density / apart));
    for (int y = -reach; y <= reach; y++)
        for (int x = -reach; x <= reach; x++) {
            vec2 by = apart * vec2(x, y), over = by + density * vec2(0.3, 0.6);
            vec4 one = 2 * texture(page, (at + by) / size);
            // where there is too much of it, there is no more of it to see
            one /= max(one.r, 1);
            float weight = exp(-narrow * dot(by, by)), weight2 = exp(-wide * dot(by, by)), weight3 = exp(-1.1 * wide * dot(over, over));
            near += weight * one, nears += weight, nearSlope += weight * one.r * by * 2 * narrow;
            far += weight2 * one, fars += weight2, farSlope += weight2 * one.r * by * 2 * wide;
            under += weight3 * one.g, unders += weight3;
        }
    near /= nears, far /= fars, nearSlope /= nears, farSlope /= fars;
    float alive = clamp(far.g / max(far.r, 0.002), 0, 1), moving = clamp(far.b / max(far.r, 0.002), 0, 1), loose = clamp(far.a / max(far.r, 0.002), 0, 1);
    float much = mix(near.r / 0.5, far.r / 0.3, moving);
    vec2 slope = mix(nearSlope, farSlope, moving);
    // it is always opaque: its edge is as wide as a pixel, however slowly there gets to be less of it
    float edge = clamp((much - 1) / max(length(mix(nearSlope / 0.5, farSlope / 0.3, moving)), 0.02) + 0.5, 0, 1);
    float covered = mix(min(2 * texture(page, at / size).r, 1) * mix(1, smoothstep(0.02, 0.08, far.r), loose), edge, loose);
    float shade = 0.13 * smoothstep(0.16, 0.6, under / unders), opaque = covered + (1 - covered) * shade;
    if (opaque < 0.004) return vec4(0);
    vec3 normal = normalize(vec3(-slope * 3.2 * density, 1));
    float shoulder = (-normal.y - 0.45 * normal.x - 0.34) / 0.16;
    // the light is on its shoulder, within the letter
    float shine = exp(-shoulder * shoulder) * smoothstep(1.2, 1.7, much) * alive * alive;
    // what is pale already has the rest of it in the shade instead
    float pale = smoothstep(0.45, 0.65, dot(tint.rgb, vec3(0.3, 0.6, 0.1)));
    vec3 colour = tint.rgb * (1 - pale * 0.45 * alive * smoothstep(0.05, 0.75, normal.y + 0.45 * normal.x));
    return vec4(mix(colour, vec3(1), 0.5 * shine) * covered / opaque, opaque);
}

// A number of a part, whose bytes are a texel.
float numberOf(int part, int index) { return uintBitsToFloat(packUnorm4x8(texelFetch(cells, ivec2(part % 128 * 11 + index, part / 128), 0))); }

// How much of what is blurred is below a place.
float below(float at) {
    float t = 1 / (1 + 0.47047 * abs(at)), rest = 0.5 * t * (0.3480242 + t * (-0.0958798 + t * 0.7478556)) * exp(-at * at);
    return at < 0 ? rest : 1 - rest;
}

// What a part adds to a cell of the field.
vec4 partAt(int part, vec2 at) {
    vec2 from = vec2(numberOf(part, 0), numberOf(part, 1)), to = vec2(numberOf(part, 2), numberOf(part, 3));
    float blur = numberOf(part, 4), scale = 1 / (sqrt(2) * blur);
    // its top and bottom slant
    float right = clamp((at.x - from.x) / max(to.x - from.x, 0.0001), 0, 1);
    from.y += right * numberOf(part, 9), to.y += right * numberOf(part, 10);
    vec2 corner = vec2(numberOf(part, 5), numberOf(part, 6));
    float width = numberOf(part, 7), height = max(numberOf(part, 8), 1);
    float much = (below((at.x - from.x) * scale) - below((at.x - to.x) * scale)) * (below((at.y - from.y) * scale) - below((at.y - to.y) * scale));
    // a body is round: at its sides, what is as far down is lower
    float round = min(0.4 * min(width, height), 12), across = at.x - corner.x, side = max(round - max(min(across, width - across), 0), 0);
    float lower = round - sqrt(round * round - side * side);
    return much * vec4(1, blur, clamp((at.y - corner.y - lower) / height, -0.25, 1.25), height);
}

// How far in from the edge of a dent a place in it is, from its left top corner. That has the outline of a drop with one part.
float depthIn(vec2 at) {
    vec2 size = tint.rg;
    float scale = 1 / (sqrt(2) * tint.b), much = clamp((below(at.x * scale) - below((at.x - size.x) * scale)) * (below(at.y * scale) - below((at.y - size.y) * scale)), 0.0005, 0.9995);
    return 0.5877 * tint.b * log(much / (1 - much));
}

// A shade on paper, the most under the edge that the light comes over. Dark paper has no darker shade, so there it is the light on the other edge.
vec4 dent(vec2 at) {
    vec2 across = vec2(0.5, 1.5) * density;
    float covered = clamp(depthIn(at) + 0.5, 0, 1), soft = 1 / (sqrt(2) * 1.6 * density);
    if (dark == 0) return vec4(vec3(0), covered * (0.02 + 0.135 * pow(below(-depthIn(at - across) * soft), 1.2)));
    return vec4(vec3(1), covered * (0.06 + 0.16 * pow(below(-depthIn(at + across) * soft), 1.2)));
}

void main() {
    if (material == FIELD) {
        result = partAt(int(tint.r + 0.5), start + gl_FragCoord.xy * cell);
        return;
    }
    if (material == DENT) {
        result = dent(uv * tint.rg);
        return;
    }
    if (material == SHADOW) {
        // on dark paper it is hardly seen, so there the light is on the edge of the sheet above
        if (uv.y > 1) discard;
        bool lit = dark != 0 && (1 - uv.y) * tint.g < density;
        result = lit ? vec4(vec3(1), 0.3 * tint.b) : vec4(vec3(0), tint.b * (dark == 0 ? 0.2 : 0.6) * pow(clamp(uv.y, 0, 1), 2.2));
        return;
    }
    vec2 at = uv * size;
    if (material == INK) {
        result = ink(at);
        if (result.a < 0.004) discard;
        return;
    }
    Field here = field(at);
    float blur = here.blur;
    float much = clamp(here.much, 0.0005, 0.9995);
    // how far in from its edge
    float depth = 0.5877 * blur * log(much / (1 - much));
    float covered = clamp(depth + 0.5, 0, 1);
    if (material == WRITTEN) {
        if (covered < 0.004) discard;
        // it goes around the edge as paper does around a cylinder: the nearer the edge, the more of it is in a pixel, and the darker
        float radius = 8 * density, turn = asin(1 - clamp(depth / radius, 0, 1));
        vec2 outwards = -here.slope / max(length(here.slope), 0.000001);
        vec4 ink = texture(page, (at + outwards * radius * (turn - sin(turn))) / size);
        result = vec4(ink.rgb / max(ink.a, 0.004) * mix(0.3, 1, cos(turn)), ink.a * covered);
        return;
    }

    // it lies on the page, and the light is above and to the left
    float strength = material == MERCURY || material == PEWTER ? 0.22 : material == GLASS ? 0.18 : 0;
    // its shadow is softer than its rim
    float under = 0;
    for (int corner = 0; corner < 4; corner++) under += field(at - density * (vec2(0.6, 1.2) + vec2(corner & 1, corner >> 1) * 3 - 1.5)).much / 4;
    float shade = strength * smoothstep(0.08, 0.95, under);
    float opaque = covered + (1 - covered) * shade;
    if (opaque < 0.004) discard;

    // it leans the more the nearer the edge, by the slope of a straight one
    vec2 leaning = -2.5066 * blur * here.slope;
    // and no more than that much of it does at an edge, for where two shapes are over each other there is none
    float most = 1.3 * pow(max(4 * here.much * (1 - here.much), 0), 0.8);
    // where it is flatter than at an edge of its own, it joins something
    float rimmed = smoothstep(0.35, 0.8, 1.3 * length(leaning) / max(most, 0.0001));
    leaning *= min(1, min(most, 1) / max(length(leaning), 0.0001));
    vec3 normal = vec3(leaning, sqrt(1 - dot(leaning, leaning)));
    vec3 to = normalize(light.xyz - vec3(at, 0));
    // the page is as it is but at the rim, where it is bent, so that a line can be read
    float rim = clamp(1 - depth / (7 * density), 0, 1);
    // as by a convex lens: by more than half as much as it is wide, some of the page would be seen twice
    vec2 bend = leaning * rim * rim * 3.4 * density;
    float edge = clamp(depth / (1.1 * density), 0, 1);

    // only the rim of metal shows how it leans, so that what joins is one flat surface
    float down = normal.y + 0.12 * normal.x;
    down *= abs(down) * rimmed;
    // the light along its upper rim, so near it that it is above what is written
    float glint = 0.42 * rimmed * smoothstep(0.6, 0.95, dot(here.slope, vec2(0.12, 0.99)) / max(length(here.slope), 0.000001)) * (1 - smoothstep(1.5 * density, 2.5 * density, depth));
    vec3 colour;
    if (material == MERCURY) colour = mercury(chrome(at, here, leaning, depth, 1.5), down, glint) * mix(1 - 0.40 * rimmed, 1, edge);
    else if (material == PEWTER) colour = pewter(chrome(at, here, leaning, depth, 1.5), down, glint) * mix(1 - 0.58 * rimmed, 1, clamp(depth / (1.8 * density), 0, 1));
    // its outline is as dark all around it, or as light on a dark page
    else if (material == GLASS) {
        float night = darkness(at);
        vec3 clear = glass(at, bend, normal, to, depth, chrome(at, here, leaning, depth, 9 * density));
        colour = mix(vec3(mix(0.36, 0.88, night)), clear, clamp((depth - 0.25 * density) / (0.8 * density), 0, 1));
    }
    // only a shade
    else colour = texture(page, uv).rgb * vec3(0.915, 0.92, 0.925) + 0.10 * darkness(at);
    result = vec4(colour * covered / opaque, opaque);
}
