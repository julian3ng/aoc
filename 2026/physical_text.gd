extends RigidBody2D

@export var text: String
@export var textScale: Vector2 = Vector2(1.0, 1.0)


# Called when the node enters the scene tree for the first time.
func _ready() -> void:
	$Label.text = text
	$Label.scale = textScale


# Called every frame. 'delta' is the elapsed time since the previous frame.
func _process(delta: float) -> void:
	pass
