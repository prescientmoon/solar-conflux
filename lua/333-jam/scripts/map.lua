local mapBackgroundSprite = love.graphics.newImage("sprites/hex-grid.png")

local mapCellSprites = {
	b = love.graphics.newImage("sprites/hex-cell-death.png"),
	["1"] = love.graphics.newImage("sprites/hex-cell-one.png"),
	["2"] = love.graphics.newImage("sprites/hex-cell-two.png"),
	["3"] = love.graphics.newImage("sprites/hex-cell-three.png"),
	unknown = love.graphics.newImage("sprites/hex-cell-unknown.png"),
	selected = love.graphics.newImage("sprites/hex-cell-selected.png")
}

local focusSfx = love.audio.newSource("sfx/whisper_6a.wav", "static")
focusSfx:setVolume(0.1)


local map = {
	".12b2.",
	"2b33b.",
	"b32b32",
	"b233b.",
	"13bb32",
	"2b33b.",
	".b21b."
}

for i, v in ipairs(map) do
	local row = {}
	for j = 1, #v do
		table.insert(row, v:sub(j, j))
	end
	map[i] = row
end

local mapState

function mapInit()
	mapState = {}
	for _, v in ipairs(map) do
		local row = {}
		for _, c in ipairs(v) do
			local state = "invisible"
			if c == "1" or c == "2" or c == "3" or c == "b" then
				state = "unknown"
			end
			table.insert(row, state)
		end
		table.insert(mapState, row)
	end
	mapSetState(1, 0, "unknown-safe")
	mapSetState(2, 0, "unknown-safe")
	mapSetState(4, 0, "unknown-safe")
end

function mapNormCoords(x, y)
	local y = clamp(0, #map, y)
	local row = map[y + 1]
	local x = clamp(0, #row, x)
	return x, y
end

function mapGet(x, y)
	return map[y + 1][x + 1], mapState[y + 1][x + 1]
end
function mapSetState(x, y, state)
	mapState[y + 1][x + 1] = state
end

local function pixelToMapCoordsAxial(px, py)
	local size = 24 / math.sqrt(3)
	-- invert the scaling
	local x = (px - 59) / size
	local y = (py - 27) / size
	-- cartesian to hex
	local q = math.sqrt(3)/3 * x - 1./3 * y
	local r = 2./3 * y
	return axialToOffset(axialRound(q, r))
end

local fx, fy

local function mapUpdateFocus()
	local mx, my = mousePos()
	local ofx, ofy = fx, fy
	fx, fy = pixelToMapCoordsAxial(mx, my)
	if fy < 0 or fy >= #map or fx < 0 or fx >= #map[fy + 1] then
		fx, fy = nil, nil
	else
		local tile, state = mapGet(fx, fy)
		if tile == "." then
			fx, fy = nil, nil
		end
	end

	if fx ~= ofx or fy ~= ofy then
		focusSfx:clone():play()
	end
end

function mapUpdate()
	if scene ~= "map" then return end
	mapUpdateFocus()
end

local function mapHexToPixel(x, y)
	local sx, sy
	if y % 2 == 0 then
		sx = 47 + 24 * x
		sy = 14 + 21 * y
	else
		sx = 59 + 24 * x
		sy = 35 + 21 * (y - 1)
	end
	return sx, sy
end

local function mapDrawFocus()
	if fx == nil and fy == nil then return end
	local sx, sy = mapHexToPixel(fx, fy)
	love.graphics.draw(mapCellSprites.selected, sx, sy)
end

function mapDraw()
	if scene ~= "map" then return end

	noink()
	love.graphics.draw(mapBackgroundSprite)
	for y=0, #map-1 do
		for x=0, #map[y+1]-1 do
			local tile, state = mapGet(x, y)
			local sprite = mapCellSprites[tile]
			if state == "unknown" then
				sprite = nil
			elseif state == "unknown-safe" then
				sprite = mapCellSprites.unknown
			end
			if sprite then
				local sx, sy = mapHexToPixel(x, y)
				love.graphics.draw(sprite, sx, sy)
			end
		end
	end

	mapDrawFocus()
end
