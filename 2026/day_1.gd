extends Node2D


@export_file("*.txt") var f
enum Part { ONE, TWO }
@export var part: Part

var lines
var i = 0
var l
var counts = {}

var best = []
var done = false
@onready var ws = get_window().size
func _ready() -> void:
	var file = FileAccess.open(f, FileAccess.READ)
	if file:
		lines = file.get_as_text().split("\n")
		l = lines.size()
		
# Called every frame. 'delta' is the elapsed time since the previous frame.
func _process(delta: float) -> void:
	if i < l:
		if (lines[i] != ""): 
			counts[lines[i]] = counts.get_or_add(lines[i], 0) + 1
			var scene = load("res://physical_text.tscn")
			var pt = scene.instantiate() as RigidBody2D
	
			pt.text = lines[i]
			pt.position.x = ws.x/2.0
			pt.position.y = ws.y*0.25
			pt.linear_velocity.x = randf_range(-100.0, 100.0)
			pt.linear_velocity.y = randf_range(-20.0, -200.0)
			add_child(pt)
		i += 1
	elif not done:
		for key in counts:
			best.append([key, counts[key]])
		best.sort_custom(func(a, b): return (a[1] > b[1]) if (part == Part.ONE) else (a[1] < b[1]))
		best = best.slice(0, 3).map(func(p): return p[0])
		$Timer.start()
		done = true

func _on_despawner_body_entered(body: Node2D) -> void:
	body.queue_free()

func _on_timer_timeout() -> void:
	var answer = str(best.reduce(func(a,b): return int(a) * int(b), 1))
	var scene = load("res://physical_text.tscn")		
	var pt = scene.instantiate() as RigidBody2D
	pt.text = "[b][i]%s[/i][/b]" % answer
	pt.position.x = ws.x/2.0
	pt.position.y = ws.y*0.25
	pt.textScale = Vector2(5.0, 5.0)
	pt.gravity_scale = 0.1
	add_child(pt)
	print(best)
	print(answer)
