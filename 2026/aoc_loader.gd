class_name AocLoader extends Node

@export_file("*.txt") var input_file
@export var override: String

enum InputHandling { LINE, TEXT, GRID }
@export var input_type: InputHandling

var lines: Array[String]
var text: String
var grid: Array[Array]
func _ready() -> void:
	var file = FileAccess.open(input_file, FileAccess.READ)
	if file:
		text = file.get_as_text().strip_edges()
	if override:
		text = override		
	if input_type == InputHandling.LINE:
		lines.assign(text.split("\n"))
	elif input_type == InputHandling.GRID:
		# this is nutty... why????
		grid = Array(
			Array(text.split("\n")).map(func(line): return Array(line.split(""))),
			TYPE_ARRAY,
			"",
			null
			)
