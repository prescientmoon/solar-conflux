require "scripts.helpers"

gameWidth, gameHeight = 240, 180

local windowWidth, windowHeight = love.window.getDesktopDimensions()
function love.resize(w, h)
	windowWidth, windowHeight = love.graphics.getDimensions()
end

function love.load()
	love.graphics.setDefaultFilter('nearest', 'nearest')
	love.window.setTitle(':3')
	love.window.setMode(windowWidth, windowHeight, { vsync = true })
	gameCanvas = love.graphics.newCanvas(gameWidth, gameHeight, { type = '2d', readable = true })
end

function love.draw()
	love.graphics.setBlendMode("alpha", "alphamultiply")
	love.graphics.clear(ink(0, true))
	love.graphics.setCanvas{gameCanvas, stencil=true}
	draw()
	love.graphics.setCanvas()
	love.graphics.setBlendMode("alpha", "premultiplied")

	local scale = math.min(
		math.floor(windowWidth / gameWidth),
		math.floor(windowHeight / gameHeight)
	)

	local paddingX = math.floor((windowWidth - scale * gameWidth) / 2)
	local paddingY = math.floor((windowHeight - scale * gameHeight) / 2)
	love.graphics.draw(gameCanvas, paddingX, paddingY, 0, scale, scale)
end

function draw()
	ink(1)
	love.graphics.rectangle(
		"fill",
		0,
		0,
		240,
		180
	)
	ink(2)
	love.graphics.rectangle(
		"fill",
		0,
		10,
		240,
		160
	)
end
