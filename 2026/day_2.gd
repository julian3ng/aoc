extends AocLoader

var loop = "roygbvroygbv"
var dists = []
func solve(input):
	var i = 0
	for c in input:
		var sl = loop.substr(1 + i % 6, 6)
		var dist = sl.findn(c) + 1
		dists.append(dist)
		i += dist
	print(i)

func solve1():
	solve(text.split(""))
		
var base_dist_values = {"r": 6, "v": 5, "b": 4, "g": 3, "y": 2, "o": 1}

func solve2():
	# the order is fixed, so just hardcode to r+v+b+g+y+o+
	var cs = Array(text.split(""))
	cs.sort_custom(func(a,b): return base_dist_values[a] > base_dist_values[b])
	solve(cs)

func _ready() -> void:
	super()
	($Visualization as Node2D).position = get_window().size / 2.0
	solve1()
	solve2()


func push_bot(i):
	var tween = create_tween()
	tween.tween_property(
		$Visualization/Robot,
		"rotation",
		($Visualization/Robot).rotation + i * TAU / 6.0,
		0.5
		)
		
var ri = 0
func _on_timer_timeout():
	print(ri)
	push_bot(dists[ri])
	ri+=1
