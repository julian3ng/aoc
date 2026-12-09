extends AocLoader

func compressed(arr: Array[String], chunk_size: int):
	var result = []
	for chunk_start in range(0, chunk_size):
		var c = arr[chunk_start]
		for i in range(chunk_start + chunk_size, arr.size(), chunk_size):
			if c == '?':
				if arr[i] != '?':
					c = arr[i]
			else:
				if arr[i] != '?' and arr[i] != c:
					return null 
		result.append(c)
	return result


func min_barcode(barcode: String):
	var chars = barcode.split("")
	for chunk_size in range(1, chars.size()):
		var comp = compressed(chars, chunk_size)
		if comp != null:
			var result = ''
			for c in comp:
				result += c
			return result
	return barcode
	
func solver():
	var s = 0
	for barcode in lines:
		var m = min_barcode(barcode)
		s += m.length()
	print(s)
	
	print(min_barcode(''.join(lines)).length())

# Called when the node enters the scene tree for the first time.
func _ready() -> void:
	super()
	solver()
	


# Called every frame. 'delta' is the elapsed time since the previous frame.
func _process(delta: float) -> void:
	pass
