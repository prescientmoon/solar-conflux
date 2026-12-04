local mapBackgroundSprite = love.graphics.newImage("sprites/hex-grid.png")

mapCellSprites = {
	b = love.graphics.newImage("sprites/hex-cell-death.png"),
	["1"] = love.graphics.newImage("sprites/hex-cell-one.png"),
	["2"] = love.graphics.newImage("sprites/hex-cell-two.png"),
	["3"] = love.graphics.newImage("sprites/hex-cell-three.png"),
	unknown = love.graphics.newImage("sprites/hex-cell-unknown.png"),
	solid = love.graphics.newImage("sprites/hex-cell-solid.png"),
	selected = love.graphics.newImage("sprites/hex-cell-selected.png"),
	boundary = love.graphics.newImage("sprites/hex-cell-boundary.png"),
	filled = love.graphics.newImage("sprites/hex-cell-filled.png")
}

mapCellSprites.selected:setFilter("nearest", "nearest")

focusSfx = love.audio.newSource("sfx/whisper_6a.wav", "static")
focusSfx:setVolume(0.1)

badClickSfx = love.audio.newSource("sfx/Collide 4.wav", "static")
flipSfx = {}
for i = 1, 4 do
	local sfx = love.audio.newSource("sfx/Flip " .. i .. ".wav", "static")
	sfx:setVolume(0.5)
	table.insert(flipSfx, sfx)
end

local goodRevealSfx = love.audio.newSource("sfx/Success 1c.wav", "static")
goodRevealSfx:setVolume(0.5)
local badRevealSfx = love.audio.newSource("sfx/Fail 1a.wav", "static")
badRevealSfx:setVolume(0.5)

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
	lockedControls = false
	fx, fy = nil, nil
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
function mapCountState(ttile, tstate)
	local count = 0
	for y=0, #map-1 do
		for x=0, #map[y+1]-1 do
			local tile, state = mapGet(x, y)
			if ttile and ttile ~= tile then goto continue end
			if tstate and tstate ~= state then goto continue end
			count = count + 1
			::continue::
		end
	end
	return count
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
local lockedControls

-- Room exploration animation variables
local afx, afy, astart, aanglestart, aanglesign
local aduration = 95

function mapEnter(cb)
	transStart(2, 3, "in", function()
		scene = "map"
		if cb then cb() end
	end, function()
		lockedControls = false
	end)
end

function mapUpdate()
	if scene ~= "map" then return end

	if not lockedControls then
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

		if (fx ~= ofx or fy ~= ofy) and fx ~= nil and fy ~= nil then
			focusSfx:clone():play()
		end
	end

	if fx ~= nil and fy ~= nil then
		local tile, state = mapGet(fx, fy)
		if not lockedControls and consumeEvent("rmb") then
			if state == "flagged" then
				mapSetState(fx, fy, "unknown")
				flipSfx[3]:clone():play()
			elseif state == "unknown" then
				mapSetState(fx, fy, "flagged")
				flipSfx[2]:clone():play()
			else
				badClickSfx:clone():play()
			end
		elseif not lockedControls and consumeEvent("lmb") then
			if state ~= "unknown" and state ~= "unknown-safe" then
				badClickSfx:clone():play()
			else
				lockedControls = true
				astart = tick.frame
				aanglestart = math.random(0, 360) / 180 * math.pi
				aanglesign = 1 - math.random(0, 1) * 2
				afx, afy = fx, fy
				if tile == "b" then
					badRevealSfx:clone():play()
				else
					goodRevealSfx:clone():play()
				end
			end
		end
	end

	if astart and tick.frame - astart >= aduration then
		local tile, _ = mapGet(afx, afy)
		mapSetState(afx, afy, "known")
		transStart(afx, afy, "out", function()
			scene = "dialogue"
			if tile == "2" then
				twoRoomDialogue(mapCountState("2", "known") - 1)
			elseif tile == "1" then
				oneRoomDialogue(mapCountState("1", "known") - 1)
			elseif tile == "b" then
				deathDialogue()
			elseif tile == "3" then
				scene = "puzzle"
				loadPuzzle(mapCountState("3", "known") - 1)
			end
		end, nil)
		astart, afx, afy = nil, nil, nil
	end

	if not lockedControls and (false or mapCountState(nil, "unknown") == 0 and mapCountState("b", "flagged") == 13) then
		lockedControls = true
		transStart(2, 3, "out", function()
			preCreditsDialogue()
			scene = "dialogue"
		end, nil)
	end
end

function mapHexToPixel(x, y)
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
	if lockedControls then return end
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
			elseif state == "flagged" then
				sprite = mapCellSprites.b
			end
			if sprite then
				local sx, sy = mapHexToPixel(x, y)
				love.graphics.draw(sprite, sx, sy)
			end
		end
	end

	for y=0, #map-1 do
		for x=0, #map[y+1]-1 do
			local tile, state = mapGet(x, y)
			if afx == x and afy == y then
				local t = awfulCurve(remap(tick.frame - astart, 0, aduration, 0, 1))
				local angle = aanglestart + aanglesign * remap(t ^ 1.6, 0, 1, 0, 1.5 * math.pi)
				local distance = remap((1 - t) ^ 0.8, 0, 1, 0, 0.8 * gameWidth)
				local sprite = mapCellSprites[tile]
				local sx, sy = mapHexToPixel(x, y)
				local px = sx + round(distance * math.cos(angle))
				local py = sy + round(distance * math.sin(angle))
				love.graphics.draw(mapCellSprites.solid, px, py)
				love.graphics.draw(sprite, px, py)
				if (tick.frame - astart) % 10 == 0 then
					local sfx
					if tile == "b" then
						sfx = badRevealSfx:clone()
						sfx:setPitch(remap((1 - t) ^ 3, 0, 1, 0.4, 1.1))
						sfx:setFilter { type="lowpass", highgain=remap((1 - t) ^ 1.5, 0, 1, 1, 0.3) }
					else
						sfx = goodRevealSfx:clone()
						sfx:setPitch(remap(t ^ 3, 0, 1, 1, 1.3))
					end
					sfx:play()
				end
			end
		end
	end

	mapDrawFocus()
end
