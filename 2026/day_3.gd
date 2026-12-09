extends AocLoader

func squares_at(y: int, x: int) -> int:
	if grid[y][x] == '.':
		return 0
	
	var max_side = min(w - x, h - y)
	var squares = 0
	for i in range(1, max_side):
		if grid[y][x + i] == '#' and grid[y + i][x + i] == '#' and grid[y + i][x] == '#':
			squares += 1
	return squares
	
func rotated_squares_at(y: int, x: int) -> int:
	var max_side = min(w - x, h - y)
	var squares = 0
	# for each bounding box of size i, need to check each 
	# index j from 1 to i for a rotated square
	# (y, x) + [(0, j), (j, i), (i, i-j), (i-j, 0)]
	for i in range(1, max_side):
		for j in range(0, i):
			if (grid[y][x+j] == '#' and grid[y+j][x+i] == '#' and grid[y+i][x+i-j] == '#' and grid[y+i-j][x] == '#'):
				#print("\tFOUND AT %s %s, bbox %s, j=%s" % [y, x, i, j])
				#print("\t\t(%s %s) (%s %s) (%s %s) (%s %s)" % [y, x+j, y+j, x+i, y+i, x+i-j, y+i-j, x])
				squares += 1
	return squares

signal continue_solving
signal squares_found(y, x, part1, part2)
func solver():
	print("solving")
	for i in range(0, h):
		for j in range(0, w):
			squares += squares_at(i, j)
			rotsquares += rotated_squares_at(i, j)
			print("emitting...")
			squares_found.emit(i, j, squares, rotsquares)
			print("waiting...")
			await continue_solving
	print("finished solving")
			
# Called when the node enters the scene tree for the first time.
var w: int
var h: int
var squares = 0
var rotsquares = 0
func _ready() -> void:
	super()
	h = grid.size() 
	w = grid[0].size()
	solver()
	print("ready done")

			
func _on_squares_found(y, x, part1, part2) -> void:
	await $Timer.timeout
	print("%s %s %s %s" % [y, x, part1, part2])
	continue_solving.emit()
