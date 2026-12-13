package avar

import (
	"fmt"
	"sync"

	"gopurs/output/gopurs_runtime"
)

// Uses gopurs_runtime for polymorphic AVar storage, ADT constructor callbacks, and lazy FnN Effect thunks.

var unitVal = gopurs_runtime.Any(nil)

type putEntry struct {
	val      gopurs_runtime.Value
	cb       gopurs_runtime.Value
	left     gopurs_runtime.Value
	right    gopurs_runtime.Value
	canceled bool
	consumed bool
}

type cbEntry struct {
	cb       gopurs_runtime.Value
	left     gopurs_runtime.Value
	right    gopurs_runtime.Value
	canceled bool
	consumed bool
}

type AVarImpl struct {
	mu       sync.Mutex
	draining bool
	isEmpty  bool
	killed   bool
	err      gopurs_runtime.Value
	val      gopurs_runtime.Value
	takes    []*cbEntry
	reads    []*cbEntry
	puts     []*putEntry
}

func unboxAVar(avar gopurs_runtime.Value) *AVarImpl {
	val := avar.AnyVal()
	if av, ok := val.(*AVarImpl); ok {
		return av
	}
	panic(fmt.Sprintf("AVar AnyVal is not AVarImpl: %T (value: %#v)", val, val))
}

func invokeCallback(cb, ctor, arg gopurs_runtime.Value) {
	gopurs_runtime.Apply2(cb, gopurs_runtime.Apply(ctor, arg), unitVal)
}

func popPut(q *[]*putEntry) *putEntry {
	for len(*q) > 0 {
		entry := (*q)[0]
		(*q)[0] = nil
		*q = (*q)[1:]
		if len(*q) == 0 {
			*q = nil
		}
		if !entry.canceled {
			entry.consumed = true
			return entry
		}
	}
	return nil
}

func popCB(q *[]*cbEntry) *cbEntry {
	for len(*q) > 0 {
		entry := (*q)[0]
		(*q)[0] = nil
		*q = (*q)[1:]
		if len(*q) == 0 {
			*q = nil
		}
		if !entry.canceled {
			entry.consumed = true
			return entry
		}
	}
	return nil
}

func popReadRaw(q *[]*cbEntry) *cbEntry {
	entry := (*q)[0]
	(*q)[0] = nil
	*q = (*q)[1:]
	if len(*q) == 0 {
		*q = nil
	}
	if entry.canceled {
		return nil
	}
	entry.consumed = true
	return entry
}

func drainVar(av *AVarImpl) {
	av.mu.Lock()
	if av.draining {
		av.mu.Unlock()
		return
	}
	av.draining = true
	locked := true
	defer func() {
		if !locked {
			av.mu.Lock()
		}
		av.draining = false
		av.mu.Unlock()
	}()

	runUnlocked := func(fn func()) {
		locked = false
		av.mu.Unlock()
		fn()
		av.mu.Lock()
		locked = true
	}

	for {
		if av.killed {
			err := av.err
			for len(av.puts) > 0 || len(av.reads) > 0 || len(av.takes) > 0 {
				for entry := popPut(&av.puts); entry != nil; entry = popPut(&av.puts) {
					cb, left := entry.cb, entry.left
					runUnlocked(func() { invokeCallback(cb, left, err) })
				}
				for entry := popCB(&av.reads); entry != nil; entry = popCB(&av.reads) {
					cb, left := entry.cb, entry.left
					runUnlocked(func() { invokeCallback(cb, left, err) })
				}
				for entry := popCB(&av.takes); entry != nil; entry = popCB(&av.takes) {
					cb, left := entry.cb, entry.left
					runUnlocked(func() { invokeCallback(cb, left, err) })
				}
			}
			break
		}

		var p *putEntry
		value := av.val

		if av.isEmpty {
			if p = popPut(&av.puts); p != nil {
				value = p.val
				av.val = p.val
				av.isEmpty = false
			}
		}

		if !av.isEmpty {
			t := popCB(&av.takes)

			rsize := len(av.reads)
			for rsize > 0 && len(av.reads) > 0 {
				rsize--
				r := popReadRaw(&av.reads)
				if r == nil {
					continue
				}
				cb, right := r.cb, r.right
				runUnlocked(func() { invokeCallback(cb, right, value) })
			}

			if t != nil {
				av.isEmpty = true
				av.val = gopurs_runtime.Value{}
				cb, right := t.cb, t.right
				runUnlocked(func() { invokeCallback(cb, right, value) })
			}
		}

		if p != nil {
			cb, right := p.cb, p.right
			runUnlocked(func() { invokeCallback(cb, right, unitVal) })
		}

		if av.killed {
			if len(av.puts) == 0 && len(av.reads) == 0 && len(av.takes) == 0 {
				break
			}
			continue
		}
		if (av.isEmpty && len(av.puts) == 0) || (!av.isEmpty && len(av.takes) == 0 && len(av.reads) == 0) {
			break
		}
	}
}

func Empty(_ gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Box(&AVarImpl{isEmpty: true})
}

func _NewVar(val gopurs_runtime.Value, _ gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Box(&AVarImpl{isEmpty: false, val: val})
}

func _KillVar(err gopurs_runtime.Value, avar gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		av.mu.Lock()
		if !av.killed {
			av.err = err
			av.killed = true
			av.isEmpty = true
			av.val = gopurs_runtime.Value{}
			av.mu.Unlock()
			drainVar(av)
		} else {
			av.mu.Unlock()
		}
		return unitVal
	})
}

func _PutVar(left, right, val, avar, cb gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		entry := &putEntry{val: val, cb: cb, left: left, right: right}
		av.mu.Lock()
		av.puts = append(av.puts, entry)
		av.mu.Unlock()

		drainVar(av)

		return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
			av.mu.Lock()
			entry.canceled = true
			if !entry.consumed {
				entry.val = gopurs_runtime.Value{}
				entry.cb = gopurs_runtime.Value{}
				entry.left = gopurs_runtime.Value{}
				entry.right = gopurs_runtime.Value{}
			}
			av.mu.Unlock()
			return unitVal
		})
	})
}

func _TryPutVar(val, avar gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		av.mu.Lock()
		if av.isEmpty && !av.killed {
			av.val = val
			av.isEmpty = false
			av.mu.Unlock()
			drainVar(av)
			return gopurs_runtime.Box(true)
		}
		av.mu.Unlock()
		return gopurs_runtime.Box(false)
	})
}

func _TakeVar(left, right, avar, cb gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		entry := &cbEntry{cb: cb, left: left, right: right}
		av.mu.Lock()
		av.takes = append(av.takes, entry)
		av.mu.Unlock()

		drainVar(av)

		return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
			av.mu.Lock()
			entry.canceled = true
			if !entry.consumed {
				entry.cb = gopurs_runtime.Value{}
				entry.left = gopurs_runtime.Value{}
				entry.right = gopurs_runtime.Value{}
			}
			av.mu.Unlock()
			return unitVal
		})
	})
}

func _TryTakeVar(_, _, nothing, just, avar gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		av.mu.Lock()
		if av.isEmpty || av.killed {
			av.mu.Unlock()
			return nothing
		}
		val := av.val
		av.val = gopurs_runtime.Value{}
		av.isEmpty = true
		av.mu.Unlock()

		drainVar(av)

		return gopurs_runtime.Apply(just, val)
	})
}

func _ReadVar(left, right, avar, cb gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		entry := &cbEntry{cb: cb, left: left, right: right}
		av.mu.Lock()
		av.reads = append(av.reads, entry)
		av.mu.Unlock()

		drainVar(av)

		return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
			av.mu.Lock()
			entry.canceled = true
			if !entry.consumed {
				entry.cb = gopurs_runtime.Value{}
				entry.left = gopurs_runtime.Value{}
				entry.right = gopurs_runtime.Value{}
			}
			av.mu.Unlock()
			return unitVal
		})
	})
}

func _TryReadVar(nothing, just, avar gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		av.mu.Lock()
		if av.isEmpty || av.killed {
			av.mu.Unlock()
			return nothing
		}
		val := av.val
		av.mu.Unlock()
		return gopurs_runtime.Apply(just, val)
	})
}

func _Status(killed, filled, empty, avar gopurs_runtime.Value) gopurs_runtime.Value {
	return gopurs_runtime.Func(func(_ gopurs_runtime.Value) gopurs_runtime.Value {
		av := unboxAVar(avar)
		av.mu.Lock()
		isKilled := av.killed
		isEmpty := av.isEmpty
		errVal := av.err
		val := av.val
		av.mu.Unlock()

		if isKilled {
			return gopurs_runtime.Apply(killed, errVal)
		}
		if isEmpty {
			return empty
		}
		return gopurs_runtime.Apply(filled, val)
	})
}
