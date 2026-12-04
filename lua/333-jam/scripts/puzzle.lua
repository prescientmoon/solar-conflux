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
		".33_",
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
		"._._.3_",
		"_.3._..",
		"._._._.",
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
}

local puzzle
local lockedControls
local puzzleState
local fx, fy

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
end

function puzzleInit()
	lockedControls = false
	loadPuzzle(9)
end

function puzzleValidCoords(x, y)
	local w, h = puzzleSize()
	return y >= 0 and y < h and x >= 0 and x < w
end

function puzzleNCoords(x, y)
	local res = {}
	for dx=-1, 1 do
		for dy=-1, 1 do
			if dx == dy and dx == 0 then goto continue end
			if puzzleValidCoords(x + dx, y + dy) then
				table.insert(res, { x + dx, y + dy })
			end
			::continue::
		end
	end
	return res
end

function puzzleNeighbours(x, y)
	local res = {}
	for _, p in ipairs(puzzleNCoords(x, y)) do
		local tile, state = puzzleGet(p[1], p[2])
		if state == "invisible" then goto continue end
		table.insert(res, { tile, state })
		::continue::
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
	local px = round((gameWidth - w) / 2)
	local py = round((gameHeight - h) / 2)
	return px, py
end

function puzzleGet(x, y)
	local tile = puzzle[y+1][x+1]
	local state = puzzleState[y+1][x+1]
	return tile, state
end

function puzzleSetState(x, y, state)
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
	for y=0, h-1 do
		for x=0, w-1 do
			local tile, state = puzzleGet(x, y)
			local px, py = puzzleQuadToPx(x, y)

			if state == "invisible" then goto continue end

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
			::continue::
		end
	end
	for y=0, h-1 do
		for x=0, w-1 do
			local tile, state = puzzleGet(x, y)
			local px, py = puzzleQuadToPx(x, y)
			if state == "invisible" or state == "empty" then goto continue end
			if not puzzleValidAt(x, y) then
				love.graphics.draw(quadCellSprites.wrong, px, py)
			end
			::continue::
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
