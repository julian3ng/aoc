extends AocLoader

func parse_button(s: String):
	if (Regex.create_from_string("^\\d+$").search(s) != null):
		return func (state: String): 
			return state + s
	if (Regex.create_from_string("^\\*\\d+$").search(s) != null):
		return func (state: String):
			var n = state.to_int()
			var nn = s.slice(1).to_int()
			return (n * nn).to_string()
	if (Regex.create_from_string("^/\\d+$").search(s) != null):
		return func (state: String):
			var n = state.to_int()
			var nn = s.slice(1).to_int()
			return (n / nn).to_string()	
	if (Regex.create_from_string("^$").search(s) != null):
		return func (state: String):
			var n = state.to_int()
			var nn = s.slice(1).to_int()
			return (n / nn).to_string()	
	
# Called when the node enters the scene tree for the first time.
func _ready() -> void:
	super()
	var r = RegEx.create_from_string("\\[(.*?)\\]")
	var results = r.search_all(text)	
	for result in results:
		print(result.get_string(1))
	
	var buttons = 
# Called every frame. 'delta' is the elapsed time since the previous frame.
func _process(delta: float) -> void:
	pass
