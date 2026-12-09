local quadCellSprites = {
	b = love.graphics.newImage("sprites/quad-cell-bomb.png"),
	["3"] = love.graphics.newImage("sprites/quad-cell-three.png"),
	flag = love.graphics.newImage("sprites/quad-cell-flag.png"),
	wrong = love.graphics.newImage("sprites/quad-cell-wrong.png"),
	selected = love.graphics.newImage("sprites/quad-cell-selected.png"),
	boundary = love.graphics.newImage("sprites/quad-cell-boundary.png"),
	locked = love.graphics.newImage("sprites/quad-cell-locked.png"),
	full = love.graphics.newImage("sprites/quad-cell-full.png")
}

local tilesize = 20

local puzzles = {
	{
		"..__",
		"..__",
		".3..",
		"___."
	},
	{
		"____",
		"_33_",
		"F33_",
		"____",
	},
	{
		"___..___",
		"3__b3__3",
		"___..___"
	},
	{
		".._.._...",
		".3_..._3.",
		"_3__.__3_",
		"._3...3_.",
		"._...._.."
	},
	{
		"...._..",
		"._._._.",
		"_3_..._",
		"._._._.",
		"._.._..",
		".._3_..",
		".___...",
		"._....."
	},
	{
		".._._._",
		"._F_F3_",
		"_F3F_..",
		"._F_F_.",
		"_._._.."
	},
	{
		".3_...",
		"___.__",
		".b___.",
		"...__.",
		"...._."
	},
	{
		"...__.",
		"_3__..",
		"___F__",
		"3____.",
		"..___.",
		"._._.."
	},
	{
		"_3b__",
		"_b___",
		"____.",
		"_____",
		".3___",
		"..___",
	},
	{
		"__FF_",
		"F__3F",
		"__FF_",
		"F3__F",
		"._FF_",
	},
	{
		"F__3_F",
		"___FF_",
		"3FFFFF",
		"FFFFFb",
		"_FF3__",
		"F__3_F",
		wrapx = true
	},
}

local puzzle
local lockedControls
local puzzleState
local fx, fy

function encodePuzzle(p)
	local res = ""
	res = res .. #p .. ";"
	for _, line in ipairs(p) do
		for _, c in ipairs(line) do
			res = res .. c
		end
	end

	if p.wrapx then
		res = res .. ";wx"
	end
	if p.wrapy then
		res = res .. ";wy"
	end

	local compressed = love.data.compress("string", "deflate", res, 9)
	local compressed64 = love.data.encode("string", "base64", compressed)
	return compressed64
end

function decodePuzzle(raw)
	local unbased = love.data.decode("string", "base64", raw)
	local uncompressed = love.data.decompress("string", "deflate", unbased)
	local i = 0
	local h, data
	for str, _ in string.gmatch(uncompressed, "([^;]+)") do
		if i == 0 then
			h = tonumber(str)
		elseif i == 1 then
			local w = #str / h
			data = {}
			for y=0,h-1 do
				local row = {}
				for x=0,w-1 do
					local ix = 1 + w * y + x
					table.insert(row, str:sub(ix, ix))
				end
				table.insert(data, row)
			end
		end
		i = i + 1
	end
	return data
end

function loadPuzzle(i)
	lockedControls = false
	puzzle = puzzles[i+1]
	local w, h = puzzleSize()
	puzzleState = {}
	puzzle = {}
	for y=0, h-1 do
		local row = {}
		for x=0, w-1 do
			table.insert(row, puzzles[i+1][y+1]:sub(x+1,x+1))
		end
		table.insert(puzzle, row)
	end
	for y=0, h-1 do
		local row = {}
		for x=0, w-1 do
			local tile = puzzle[y + 1][x + 1]
			local state = "fixed"
			if tile == "_" then
				state = "empty"
			elseif tile == "." then
				state = "invisible"
			end
			table.insert(row, state)
		end
		table.insert(puzzleState, row)
	end
	if puzzles[i+1].wrapx then
		puzzle.wrapx = true
	end
	if puzzles[i+1].wrapy then
		puzzle.wrapy = true
	end
end

function puzzleInit()
	lockedControls = false
	loadPuzzle(0)
end

function puzzleValidCoords(x, y)
	local w, h = puzzleSize()
	return (puzzle.wrapy or y >= 0 and y < h) and (puzzle.wrapx or x >= 0 and x < w)
end

function puzzleNormCoords(x, y)
	if not puzzleValidCoords(x, y) then return nil, nil end
	local w, h = puzzleSize()
	return (x + w) % w, (y + h) % h
end

function puzzleNCoords(x, y)
	local res = {}
	for dx=-1, 1 do
		for dy=-1, 1 do
			if dx ~= dy or dx ~= 0 then
				local vx, vy = puzzleNormCoords(x + dx, y + dy)
				if vx ~= nil and vy ~= nil then
					table.insert(res, { vx, vy })
				end
			end
		end
	end
	return res
end

function puzzleNeighbours(x, y)
	local res = {}
	for _, p in ipairs(puzzleNCoords(x, y)) do
		local tile, state = puzzleGet(p[1], p[2])
		if state ~= "invisible" then
			table.insert(res, { tile, state })
		end
	end
	return res
end

function puzzleValidAt(x, y)
	local tile, state = puzzleGet(x, y)
	if state == "empty" then return false end
	local isThree = tile == "3" or state == "three"
	if not isThree then return true end
	local count = 0
	for _, p in ipairs(puzzleNeighbours(x, y)) do
		local isBomb = p[1] == "b" or p[2] == "flagged"
		if isBomb then count = count + 1 end
	end
	return count == 3
end
function puzzleValid()
	local w, h = puzzleSize()
	for y=0, h-1 do
		for x=0, w-1 do
			if not puzzleValidAt(x, y) then return false end
		end
	end
	return true
end

function puzzleUpdate()
	if scene ~= "puzzle" then return end

	if not lockedControls then
		local w, h = puzzleSize()
		local mx, my = mousePos()
		local ofx, ofy = fx, fy
		local cx, cy = puzzleCorner()
		fx = math.floor((mx - cx) / (tilesize - 1))
		fy = math.floor((my - cy) / (tilesize - 1))
		if not puzzleValidCoords(fx, fy) then
			fx, fy = nil, nil
		else
			local tile, state = puzzleGet(fx, fy)
			if tile == "." or state == "fixed" or state == "invisible" then
				fx, fy = nil, nil
			end
		end

		if (fx ~= ofx or fy ~= ofy) and fx ~= nil and fy ~= nil then
			focusSfx:clone():play()
		end
	end

	if fx ~= nil and fy ~= nil then
		local tile, state = puzzleGet(fx, fy)
		if not lockedControls and consumeEvent("rmb") then
			if state == "flagged" then
				puzzleSetState(fx, fy, "empty")
				flipSfx[3]:clone():play()
			elseif state == "empty" then
				puzzleSetState(fx, fy, "flagged")
				flipSfx[2]:clone():play()
			else
				badClickSfx:clone():play()
			end
		elseif not lockedControls and consumeEvent("lmb") then
			if state == "three" then
				puzzleSetState(fx, fy, "empty")
				flipSfx[3]:clone():play()
			elseif state == "empty" then
				puzzleSetState(fx, fy, "three")
				flipSfx[2]:clone():play()
			else
				badClickSfx:clone():play()
			end
		end
	end

	if not lockedControls and (puzzleValid() or false) then
		lockedControls = true
		mapEnter(function()
			lockedControls = false
		end)
	end
end

function puzzleSize()
	local h = #puzzle
	local w = #puzzle[1]
	return w, h
end

function puzzleSizePx()
	local w, h = puzzleSize()
	local wp = 1 + (tilesize - 1) * w
	local hp = 1 + (tilesize - 1) * h
	return wp, hp
end

function puzzleCorner()
	local w, h = puzzleSizePx()
	local px = math.floor((gameWidth - w) / 2)
	local py = math.floor((gameHeight - h) / 2)
	return px, py
end

function puzzleGet(x, y)
	local w, h = puzzleSize()
	x, y = puzzleNormCoords(x, y)
	local tile = puzzle[y+1][x+1]
	local state = puzzleState[y+1][x+1]
	return tile, state
end

function puzzleSetState(x, y, state)
	x, y = puzzleNormCoords(x, y)
	puzzleState[y+1][x+1] = state
end

function puzzleQuadToPx(x, y)
	local cx, cy = puzzleCorner()
	local px = 1 + (tilesize - 1) * x + cx
	local py = 1 + (tilesize - 1) * y + cy
	return px, py
end

function puzzleDraw()
	if scene ~= "puzzle" then return end

	noink()
	local cx, cy = puzzleCorner()
	local w, h = puzzleSize()
	local minX, maxX = 0, w-1
	local minY, maxY = 0, h-1
	if puzzle.wrapx then
		local extraX = math.ceil(cx / (tilesize - 1))
		minX = -extraX
		maxX = maxX + extraX
	end
	if puzzle.wrapy then
		local extraY = math.ceil(cx / (tilesize - 1))
		minY = -extraY
		maxY = maxY + extraY
	end

	for y=minY, maxY do
		for x=minX, maxX do
			local tile, state = puzzleGet(x, y)
			local px, py = puzzleQuadToPx(x, y)

			if state ~= "invisible" then
				love.graphics.draw(quadCellSprites.boundary, px, py)

				local sprite
				if state == "flagged" or tile == "b" then
					sprite = quadCellSprites.flag
				elseif state == "three" or tile == "3" then
					sprite = quadCellSprites["3"]
				elseif tile == "F" then
					sprite = quadCellSprites.full
				end
				if sprite then
					love.graphics.draw(sprite, px, py)
				end
				if state == "fixed" then
					love.graphics.draw(quadCellSprites.locked, px, py)
				end
			end
		end
	end
	for y=minY, maxY do
		for x=minX, maxX do
			local tile, state = puzzleGet(x, y)
			local px, py = puzzleQuadToPx(x, y)
			if state ~= "invisible" and state ~= "empty" then
				if not puzzleValidAt(x, y) then
					love.graphics.draw(quadCellSprites.wrong, px, py)
				end
			end
		end
	end

	puzzleDrawFocus()
end

function puzzleDrawFocus()
	if lockedControls then return end
	if fx == nil and fy == nil then return end
	local px, py = puzzleQuadToPx(fx, fy)
	love.graphics.draw(quadCellSprites.selected, px, py)
end
