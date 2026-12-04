package Purust_DataLayout

import "gopurs/output/gopurs_runtime"

func MemberLayoutImpl(fallback gopurs_runtime.Value, enums gopurs_runtime.Value, moduleName gopurs_runtime.Value, typeName gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(gopurs_runtime.Apply(gopurs_runtime.Apply(fallback, enums), moduleName), typeName)
}
