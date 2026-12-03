tick = require "libs.tick" -- framerate lock library

require "scripts.helpers"
require "scripts.hex"
require "scripts.map"

gameWidth, gameHeight = 240, 180

local windowWidth, windowHeight = love.window.getDesktopDimensions()
function love.resize(_w, _h)
	windowWidth, windowHeight = love.graphics.getDimensions()

	scale = math.min(
		math.floor(windowWidth / gameWidth),
		math.floor(windowHeight / gameHeight)
	)

	paddingX = math.floor((windowWidth - scale * gameWidth) / 2)
	paddingY = math.floor((windowHeight - scale * gameHeight) / 2)
end

function love.load()
	love.graphics.setDefaultFilter('nearest', 'nearest')
	love.window.setTitle(':3')
	love.window.setMode(windowWidth, windowHeight, { vsync = true })
	gameCanvas = love.graphics.newCanvas(gameWidth, gameHeight, { type = '2d', readable = true })
	tick.framerate = 60
	tick.rate = 0.0166667
	love.resize()
	initAll()
end

function love.draw()
	love.graphics.setBlendMode("alpha", "alphamultiply")
	love.graphics.clear(ink(0, true))
	love.graphics.setCanvas{gameCanvas, stencil=true}
	draw()
	love.graphics.setCanvas()
	love.graphics.setBlendMode("alpha", "premultiplied")
	love.graphics.draw(gameCanvas, paddingX, paddingY, 0, scale, scale)
end

function draw()
	mapDraw()
end

-- Resets progress
function initAll()
	mapInit()
	print(mapGet(0, 0))
end

function love.update(dt)
	mapUpdate()
end

function mousePos()
	local ax, ay = love.mouse.getPosition()
	local x = (ax - paddingX) / scale
	local y = (ay - paddingY) / scale
	return x, y
end
