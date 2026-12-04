package Purust_Dependencies

import "gopurs/output/gopurs_runtime"

func ClosureImpl(fallback gopurs_runtime.Value, edges gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Apply(fallback, edges)
}
