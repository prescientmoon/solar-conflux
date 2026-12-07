tick = require "libs.tick" -- framerate lock library

require "scripts.helpers"
require "scripts.hex"
require "scripts.map"
require "scripts.puzzle"
require "scripts.transition"
require "scripts.dialogue"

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

music = {}
musicIx = 0

function love.load()
	love.graphics.setDefaultFilter('nearest', 'nearest')
	love.window.setTitle(':3')
	love.window.setMode(windowWidth, windowHeight, { vsync = true })
	gameCanvas = love.graphics.newCanvas(gameWidth, gameHeight, { type = '2d', readable = true })
	tick.framerate = 60
	tick.rate = 0.0166667
	love.resize()
	initAll()

	mainFontIndex = 0
	mainFontSize = 19
	mainFonts = {
		love.graphics.newFont("fonts/VeniceClassic.ttf", 19, "mono", 2),
		love.graphics.newFont("fonts/rainyhearts.ttf", 16, "mono", 2),
		love.graphics.newFont("fonts/pixel-arial-14.otf", 13, "mono", 2),
		love.graphics.newFont("fonts/ari-w9500-bold.ttf", 11, "mono", 2),
	}

	for _, font in ipairs(mainFonts) do
		font:setFilter("nearest", "nearest")
	end

	songs = {
		"Taberna Tritones (v3).mp3",
		"Βεκος.mp3",
		"Σωράτης δακρύει 1.mp3"
	}

	for _, song in ipairs(songs) do
		table.insert(music, love.audio.newSource("music/" .. song, "stream"))
	end
end

function getFont()
	return mainFonts[1 + mainFontIndex % #mainFonts]
end

function love.draw()
	love.graphics.setFont(getFont())
	love.graphics.setBlendMode("alpha", "alphamultiply")
	love.graphics.clear(ink(background, true))
	love.graphics.setCanvas{gameCanvas, stencil=true}
	love.graphics.clear(ink(background, true))
	draw()
	love.graphics.setCanvas()
	love.graphics.setBlendMode("alpha", "premultiplied")
	noink()
	love.graphics.draw(gameCanvas, paddingX, paddingY, 0, scale, scale)
end

function draw()
	mapDraw()
	puzzleDraw()
	dialogueDraw()
	transDraw()
end

-- Resets progress !!!
function initAll()
	background = 0
	mapInit()
	puzzleInit()
	dialogueInit()
end

function love.update(dt)
	transUpdate()
	mapUpdate()
	puzzleUpdate()
	dialogueUpdate()

	local playing = music[1]:isPlaying()
			or music[2]:isPlaying()
			or music[3]:isPlaying()
	if not playing then
		music[1 + (musicIx % #music)]:play()
		musicIx = musicIx + 1
	end

	if consumeEvent("f") then
		mainFontIndex = mainFontIndex + 1
	end
end

function mousePos()
	local ax, ay = love.mouse.getPosition()
	local x = (ax - paddingX) / scale
	local y = (ay - paddingY) / scale
	return x, y
end

local unconsumed = {}

function love.mousepressed(x, y, button, istouch, presses)
	if button == 1 then
		unconsumed.lmb = tick.frame
	elseif button == 2 then
		unconsumed.rmb = tick.frame
	end
end

function love.keypressed(key, scancode, isrepeat)
	if isrepeat then return end
	if key == "z" or key == "space" then
		unconsumed.space = tick.frame
	elseif key == "f" then
		unconsumed.f = tick.frame
	end
end

function consumeEvent(tag)
	if unconsumed[tag] and tick.frame - unconsumed[tag] < 2 then
		unconsumed[tag] = nil
		return true
	end

	return false
end
