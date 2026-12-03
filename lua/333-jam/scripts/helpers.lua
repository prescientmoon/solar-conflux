-- split sprite sheet into quads
function generateQuads(image, w, h, cols, rows)
	local sheetW, sheetH = image:getWidth(), image:getHeight()
	local out = {}

	for row = 0, rows-1 do
		for col = 0, cols-1 do
			local x, y = col * w, row * h
			if x + w <= sheetW and y + h <= sheetH then
				table.insert(out,
					love.graphics.newQuad(x, y, w, h, sheetW, sheetH)
				)
			end
		end
	end

	return out
end

function lerp(a, b, t)
	return a + (b - a) * t
end

function round(n)
  return math.floor(n + 0.5)
end

function clamp(low, high, n)
	return math.min(math.max(low, n), high)
end

-- axis aligned bounding box collision
function aabb(x1, y1, w1, h1, x2, y2, w2, h2)
	return x1 < x2 + w2 and
		x2 < x1 + w1 and
		y1 < y2 + h2 and
		y2 < y1 + h1
end

--remap value from a, b to c, d
function remap(val, low, high, low2, high2)
	return low2 + (val - low) * (high2 - low2) / (high - low)
end

--color palette system
pal = {}

-- function to convert hexcode to RGB and return raw color data or set love2d color
function fromHex(hex,raw)
	local r, g, b, a
	if #hex == 6 then
		a = 0xFF
		r, g, b = hex:match("^(%x%x)(%x%x)(%x%x)$")
	else
		error(("Invalid hex color “%s” (expected 6 hex digits)"):format(hex))
	end
	r = tonumber(r, 16) / 255
	g = tonumber(g, 16) / 255
	b = tonumber(b, 16) / 255
	a = tonumber(a, 16) / 255
	if raw then
		return r, g, b, a
	else
		love.graphics.setColor(r, g, b, a)
	end
end

local theme = {
	"101323",
	"711919",
	"d6d4cb"
}

function ink(ix, raw)
	return fromHex(theme[ix + 1], raw)
end

function noink()
	love.graphics.setColor(1, 1, 1, 1)
end

function awfulCurve(traw)
	local texp
	if traw >= 0.9 then
		texp = remap(
			1 - math.pow(1 - remap(traw, 0.9, 1, 0, 1), 2),
			0, 1,
			0.9, 1
		)
	elseif traw >= 0.7 and traw < 0.9 then
		texp = remap(
			1 - math.pow(1 - remap(traw, 0.7, 0.9, 0, 1), 2),
			0, 1,
			0.93, 0.9
		)
	elseif traw >= 0.3 and traw < 0.7 then
		texp = remap(
			1 - math.pow(1 - remap(traw, 0.3, 0.7, 0, 1), 2),
			0, 1,
			0.9, 0.93
		)
	else
		texp = remap(
			math.pow(remap(traw, 0, 0.3, 0, 1), 4),
			0, 1,
			0, 0.9
		)
	end
	return texp
end
