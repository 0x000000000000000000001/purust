package Purust_Analysis_RecordLayouts

import (
	"gopurs/output/gopurs_runtime"
	"unsafe"
)

type TypeVisitSet struct {
	normal  map[unsafe.Pointer]struct{}
	foreign map[unsafe.Pointer]struct{}
}

func NewTypeVisitSet(capHint int64) *TypeVisitSet {
	c := int(capHint)
	if c < 64 {
		c = 64
	}
	return &TypeVisitSet{
		normal:  make(map[unsafe.Pointer]struct{}, c),
		foreign: make(map[unsafe.Pointer]struct{}, 64),
	}
}

func MarkVisitedType(s *TypeVisitSet, inForeign bool, ty gopurs_runtime.Value) bool {
	if ty.UnsafePtr == nil {
		return false
	}
	m := s.normal
	if inForeign {
		m = s.foreign
	}
	if _, ok := m[ty.UnsafePtr]; ok {
		return true
	}
	m[ty.UnsafePtr] = struct{}{}
	return false
}
