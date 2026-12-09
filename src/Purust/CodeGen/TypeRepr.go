package Purust_CodeGen_TypeRepr

import "gopurs/output/gopurs_runtime"

func SanitizeIdentImpl(fallback gopurs_runtime.Value, value gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(fallback, value)
}

func CodegenExprTypeWithValueEnumsImpl(fallback gopurs_runtime.Value, enums gopurs_runtime.Value, currentMod gopurs_runtime.Value, isRet gopurs_runtime.Value, ty gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(gopurs_runtime.Apply(gopurs_runtime.Apply(gopurs_runtime.Apply(fallback, enums), currentMod), isRet), ty)
}

func BoxUnboxImpl(reference gopurs_runtime.Value, renames gopurs_runtime.Value, enums gopurs_runtime.Value, fields gopurs_runtime.Value, currentMod gopurs_runtime.Value, expected gopurs_runtime.Value, actual gopurs_runtime.Value, code gopurs_runtime.Value) gopurs_runtime.Value {
	r := gopurs_runtime.Apply(reference, renames)
	r = gopurs_runtime.Apply(r, enums)
	r = gopurs_runtime.Apply(r, fields)
	r = gopurs_runtime.Apply(r, currentMod)
	r = gopurs_runtime.Apply(r, expected)
	r = gopurs_runtime.Apply(r, actual)
	return gopurs_runtime.Apply(r, code)
}

func FieldBaseImpl(reference gopurs_runtime.Value, renames gopurs_runtime.Value, field gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(gopurs_runtime.Apply(reference, renames), field)
}

func RecordFieldIdentImpl(reference gopurs_runtime.Value, renames gopurs_runtime.Value, field gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(gopurs_runtime.Apply(reference, renames), field)
}

func RecordStructNameImpl(reference gopurs_runtime.Value, renames gopurs_runtime.Value, fields gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(gopurs_runtime.Apply(reference, renames), fields)
}
