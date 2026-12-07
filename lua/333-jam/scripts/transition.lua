local transSfx = love.audio.newSource("sfx/Misc_MonsterGrowl.wav", "static")
transSfx:setPitch(2.5)
transSfx:setVolume(1.1)

-- Transitions from/to the map
local tfx, tfy, tstart, tkind, tmidcallback, tendcallback, tduration, tcolors
local tbaseduration = 40

function transStart(x, y, kind, midcallback, endcallback, colors, mult)
	tfx, tfy, tkind, tmidcallback, tendcallback = x, y, kind, midcallback, endcallback
	tduration = tbaseduration * (mult or 1)
	tcolors = colors or { 1, 0 }
	tstart = tick.frame
	transSfx:clone():play()
end

function transitioning()
	return not not tstart
end

function transUpdate()
	if tstart and tick.frame - tstart >= tduration / 2 and tmidcallback then
		tmidcallback()
		tmidcallback = nil
	elseif tstart and tick.frame - tstart >= tduration then
		if tendcallback then
			tendcallback()
			tendcallback = nil
		end
		tstart = nil
	end
end

local sw, sh = mapCellSprites.boundary:getWidth(), mapCellSprites.boundary:getHeight()

function transDraw()
	if not tstart then return end
	local traw = remap(tick.frame - tstart, 0, tduration, 0, 1)
	local t = traw^1.2
	if tkind == "in" then t = 1 - t end
	local sx, sy = mapHexToPixel(tfx, tfy)

	for j, col in ipairs(tcolors) do
		local tmin = math.max(0, t * (#tcolors + 1) - j)
		local tmax = math.min(1, t * (#tcolors + 1) - j + 1)
		ink(col)
		for i = round(tmin * gameWidth * 1.3), round(tmax * gameWidth * 1.3) do
			local r = i
			love.graphics.setLineWidth(2)
			love.graphics.circle("line", sx + sw / 2, sy + sw / 2, r, r)
		end
	end
end
