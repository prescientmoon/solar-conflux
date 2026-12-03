-- Transitions from/to the map
local tfx, tfy, tstart, tkind, tmidcallback, tendcallback
local tduration = 40

function transStart(x, y, kind, midcallback, endcallback)
	tfx, tfy, tkind, tmidcallback, tendcallback = x, y, kind, midcallback, endcallback
	tstart = tick.frame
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

	local cols = { 1, 0 }
	for j, col in ipairs(cols) do
		local tmin = math.max(0, t * (#cols + 1) - j)
		local tmax = math.min(1, t * (#cols + 1) - j + 1)
		ink(col)
		for i = round(tmin * gameWidth * 1.3), round(tmax * gameWidth * 1.3) do
			local r = i
			love.graphics.setLineWidth(2)
			love.graphics.circle("line", sx + sw / 2, sy + sw / 2, r, r)
		end
	end
end
