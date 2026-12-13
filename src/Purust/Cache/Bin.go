package Purust_Cache_Bin

import (
	"bytes"
	"crypto/sha256"
	"encoding/binary"
	"encoding/hex"
	"io"
	"math"
	"os"
	"path/filepath"
	"strconv"
	"sync"
	"sync/atomic"
)

const cacheV1Magic = "PURUST-CACHE-V1\n"
const binBlobMagic = "PURUST-BINBLOB1\n"

type TypeHashCache struct {
	ptrs   any
	hashes [][32]byte
}

type BinWriter struct {
	buf        []byte
	strIdx     map[string]int32
	isTypeNode bool
	parent     *BinWriter
	hashCache  *TypeHashCache

	typePtrs   any
	typeBytes  map[string]int32
	typeStrs   []string
	typeStrIdx map[string]int32
	typeDefs   []byte
	typeCount  int32
	nodeW      *BinWriter
}

type BinReader struct {
	data          []byte
	pos           int
	ok            bool
	strings       []string
	presetStrings []string
	typeCount     int
	typeReader    *BinReader
}

type BinBytes struct {
	ok   bool
	data []byte
}

type LiveState struct {
	mu     sync.RWMutex
	frozen atomic.Bool
	impls  map[string]map[string]string
	ifaces map[string]string
	hits   map[string]struct{}
}

type memoSlot struct {
	done     chan struct{}
	val      any
	panicVal any
}

type ImplMemo struct {
	mu    sync.Mutex
	slots map[string]*memoSlot
}

func NewWriter() *BinWriter {
	return &BinWriter{
		buf:    make([]byte, 0, 256),
		strIdx: make(map[string]int32, 32),
	}
}

func NewTypeHashCache() *TypeHashCache {
	return &TypeHashCache{
		hashes: make([][32]byte, 0, 64),
	}
}

func NewHashWriter(cache *TypeHashCache) *BinWriter {
	return &BinWriter{
		buf:       make([]byte, 0, 256),
		strIdx:    make(map[string]int32, 32),
		hashCache: cache,
	}
}

func appendUvarint(buf []byte, u uint64) []byte {
	var tmp [binary.MaxVarintLen64]byte
	n := binary.PutUvarint(tmp[:], u)
	return append(buf, tmp[:n]...)
}

func WriteU8(w *BinWriter, v int64) {
	w.buf = append(w.buf, byte(v))
}

func WriteVarInt(w *BinWriter, v int64) {
	u := uint64((v << 1) ^ (v >> 63))
	w.buf = appendUvarint(w.buf, u)
}

func WriteF64(w *BinWriter, v float64) {
	var tmp [8]byte
	binary.LittleEndian.PutUint64(tmp[:], math.Float64bits(v))
	w.buf = append(w.buf, tmp[:]...)
}

func WriteStr(w *BinWriter, s string) {
	if w.isTypeNode {
		p := w.parent
		if p.hashCache != nil {
			w.buf = appendUvarint(w.buf, uint64(len(s)))
			w.buf = append(w.buf, s...)
			return
		}
		idx, ok := p.typeStrIdx[s]
		if !ok {
			idx = int32(len(p.typeStrs))
			p.typeStrs = append(p.typeStrs, s)
			p.typeStrIdx[s] = idx
		}
		w.buf = appendUvarint(w.buf, uint64(idx))
		return
	}
	if idx, ok := w.strIdx[s]; ok {
		w.buf = appendUvarint(w.buf, uint64(idx)<<1)
		return
	}
	idx := int32(len(w.strIdx))
	w.strIdx[s] = idx
	w.buf = appendUvarint(w.buf, (uint64(len(s))<<1)|1)
	w.buf = append(w.buf, s...)
}

func WriteTypeRef(w *BinWriter, idx int64) {
	hc := w.hashCache
	if hc == nil && w.parent != nil {
		hc = w.parent.hashCache
	}
	if hc != nil {
		if idx >= 0 && int(idx) < len(hc.hashes) {
			w.buf = append(w.buf, hc.hashes[int(idx)][:]...)
		}
		return
	}
	WriteVarInt(w, idx)
}

func LookupTypePtr[T comparable](w *BinWriter, ty T) int64 {
	if w.hashCache != nil {
		if w.hashCache.ptrs == nil {
			return -1
		}
		if idx, ok := w.hashCache.ptrs.(map[T]int32)[ty]; ok {
			return int64(idx)
		}
		return -1
	}
	if w.typePtrs == nil {
		return -1
	}
	if idx, ok := w.typePtrs.(map[T]int32)[ty]; ok {
		return int64(idx)
	}
	return -1
}

func BeginTypeNode(w *BinWriter) *BinWriter {
	if w.nodeW == nil {
		if w.hashCache == nil {
			w.typeBytes = make(map[string]int32, 32)
			w.typeStrIdx = make(map[string]int32, 32)
			w.typeDefs = make([]byte, 0, 256)
		}
		w.nodeW = &BinWriter{
			buf:        make([]byte, 0, 64),
			isTypeNode: true,
			parent:     w,
		}
	}
	w.nodeW.buf = w.nodeW.buf[:0]
	return w.nodeW
}

func CommitTypeNode[T comparable](w *BinWriter, ty T) int64 {
	if w.hashCache != nil {
		if w.hashCache.ptrs == nil {
			w.hashCache.ptrs = make(map[T]int32, 64)
		}
		sum := sha256.Sum256(w.nodeW.buf)
		idx := int32(len(w.hashCache.hashes))
		w.hashCache.hashes = append(w.hashCache.hashes, sum)
		w.hashCache.ptrs.(map[T]int32)[ty] = idx
		return int64(idx)
	}
	if w.typePtrs == nil {
		w.typePtrs = make(map[T]int32, 32)
	}
	ptrs := w.typePtrs.(map[T]int32)
	raw := w.nodeW.buf
	if idx, ok := w.typeBytes[string(raw)]; ok {
		ptrs[ty] = idx
		return int64(idx)
	}
	idx := w.typeCount
	w.typeCount++
	w.typeBytes[string(raw)] = idx
	ptrs[ty] = idx
	w.typeDefs = append(w.typeDefs, raw...)
	return int64(idx)
}

func FinishWriter(w *BinWriter) *BinBytes {
	if w.typeCount == 0 {
		out := make([]byte, 1+len(w.buf))
		out[0] = 0
		copy(out[1:], w.buf)
		return &BinBytes{ok: true, data: out}
	}
	est := 16 + len(w.typeDefs) + len(w.buf) + len(w.typeStrs)*12
	out := make([]byte, 0, est)
	out = appendUvarint(out, uint64(w.typeCount))
	out = appendUvarint(out, uint64(len(w.typeStrs)))
	for _, s := range w.typeStrs {
		out = appendUvarint(out, uint64(len(s)))
		out = append(out, s...)
	}
	out = appendUvarint(out, uint64(len(w.typeDefs)))
	out = append(out, w.typeDefs...)
	out = append(out, w.buf...)
	return &BinBytes{ok: true, data: out}
}

func readUvarint(r *BinReader) uint64 {
	if !r.ok || r.pos >= len(r.data) {
		r.ok = false
		return 0
	}
	u, n := binary.Uvarint(r.data[r.pos:])
	if n <= 0 {
		r.ok = false
		return 0
	}
	r.pos += n
	return u
}

func NewReader(b *BinBytes) *BinReader {
	if b == nil || !b.ok {
		return &BinReader{ok: false}
	}
	r := &BinReader{data: b.data, pos: 0, ok: true}
	tc := readUvarint(r)
	if !r.ok || tc == 0 {
		return r
	}
	strCount := readUvarint(r)
	if !r.ok || strCount > uint64(len(r.data)-r.pos) {
		r.ok = false
		return r
	}
	strs := make([]string, int(strCount))
	for i := 0; i < int(strCount); i++ {
		slen := readUvarint(r)
		if !r.ok || slen > uint64(len(r.data)-r.pos) {
			r.ok = false
			return r
		}
		end := r.pos + int(slen)
		strs[i] = string(r.data[r.pos:end])
		r.pos = end
	}
	defsLen := readUvarint(r)
	if !r.ok || defsLen > uint64(len(r.data)-r.pos) {
		r.ok = false
		return r
	}
	defsEnd := r.pos + int(defsLen)
	r.typeCount = int(tc)
	r.typeReader = &BinReader{
		data:          r.data[r.pos:defsEnd],
		pos:           0,
		ok:            true,
		presetStrings: strs,
	}
	r.pos = defsEnd
	return r
}

func ReaderTypeCount(r *BinReader) int64 {
	if r == nil || !r.ok {
		return 0
	}
	return int64(r.typeCount)
}

func ReaderTypeStream(r *BinReader) *BinReader {
	if r == nil || r.typeReader == nil {
		return &BinReader{ok: false}
	}
	return r.typeReader
}

func CheckTypeStreamEnd(r *BinReader) {
	if r == nil || !r.ok {
		return
	}
	if r.typeReader != nil && (!r.typeReader.ok || r.typeReader.pos != len(r.typeReader.data)) {
		r.ok = false
	}
}

func ReadU8(r *BinReader) int64 {
	if !r.ok || r.pos >= len(r.data) {
		r.ok = false
		return 0
	}
	v := r.data[r.pos]
	r.pos++
	return int64(v)
}

func ReadVarInt(r *BinReader) int64 {
	u := readUvarint(r)
	if !r.ok {
		return 0
	}
	return int64((u >> 1) ^ -(u & 1))
}

func ReadF64(r *BinReader) float64 {
	if !r.ok || r.pos+8 > len(r.data) {
		r.ok = false
		return 0
	}
	bits := binary.LittleEndian.Uint64(r.data[r.pos : r.pos+8])
	r.pos += 8
	return math.Float64frombits(bits)
}

func ReadStr(r *BinReader) string {
	if r.presetStrings != nil {
		idx := readUvarint(r)
		if !r.ok || idx >= uint64(len(r.presetStrings)) {
			r.ok = false
			return ""
		}
		return r.presetStrings[int(idx)]
	}
	code := readUvarint(r)
	if !r.ok {
		return ""
	}
	if (code & 1) == 0 {
		idx := code >> 1
		if idx >= uint64(len(r.strings)) {
			r.ok = false
			return ""
		}
		return r.strings[int(idx)]
	}
	slen := code >> 1
	if slen > uint64(len(r.data)-r.pos) {
		r.ok = false
		return ""
	}
	end := r.pos + int(slen)
	s := string(r.data[r.pos:end])
	r.pos = end
	r.strings = append(r.strings, s)
	return s
}

func ReaderOk(r *BinReader) bool {
	return r != nil && r.ok
}

func ReaderAtEnd(r *BinReader) bool {
	return r != nil && r.ok && r.pos == len(r.data)
}

func FailReader(r *BinReader) {
	if r != nil {
		r.ok = false
	}
}

func BinBytesOk(b *BinBytes) bool {
	return b != nil && b.ok
}

func validHex64(s string) bool {
	if len(s) != 64 {
		return false
	}
	for i := 0; i < 64; i++ {
		c := s[i]
		if !((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) {
			return false
		}
	}
	return true
}

func cacheFilePath(dir string, key string) (string, bool) {
	if !validHex64(key) {
		return "", false
	}
	return filepath.Join(dir, "v1", key+".bin"), true
}

var (
	tmpSeq          atomic.Uint64
	procPid         = strconv.Itoa(os.Getpid())
	createdCacheDir sync.Map
)

func randomTmpSuffix() string {
	return procPid + "." + strconv.FormatUint(tmpSeq.Add(1), 36)
}

func ensureCacheDir(dir string) error {
	if _, ok := createdCacheDir.Load(dir); ok {
		return nil
	}
	if err := os.MkdirAll(dir, 0o755); err != nil {
		return err
	}
	createdCacheDir.Store(dir, struct{}{})
	return nil
}

func SaveCacheFile(dir string, key string, modName string, meta *BinBytes, code *BinBytes, impl *BinBytes) bool {
	file, ok := cacheFilePath(dir, key)
	if !ok || !BinBytesOk(meta) || !BinBytesOk(code) || !BinBytesOk(impl) {
		return false
	}
	if len(modName) > 0xffff || len(meta.data) > 0x7fffffff || len(code.data) > 0x7fffffff || len(impl.data) > 0x7fffffff {
		return false
	}
	if err := ensureCacheDir(filepath.Dir(file)); err != nil {
		return false
	}
	metaSum := sha256.Sum256(meta.data)
	codeSum := sha256.Sum256(code.data)
	implSum := sha256.Sum256(impl.data)

	headerLen := len(cacheV1Magic) + 64 + 4 + len(modName) + 12 + 96
	totalLen := headerLen + len(meta.data) + len(code.data) + len(impl.data)
	buf := make([]byte, totalLen)
	off := 0
	off += copy(buf[off:], cacheV1Magic)
	off += copy(buf[off:], key)
	binary.LittleEndian.PutUint32(buf[off:off+4], uint32(len(modName)))
	off += 4
	off += copy(buf[off:], modName)
	binary.LittleEndian.PutUint32(buf[off:off+4], uint32(len(meta.data)))
	binary.LittleEndian.PutUint32(buf[off+4:off+8], uint32(len(code.data)))
	binary.LittleEndian.PutUint32(buf[off+8:off+12], uint32(len(impl.data)))
	off += 12
	off += copy(buf[off:], metaSum[:])
	off += copy(buf[off:], codeSum[:])
	off += copy(buf[off:], implSum[:])
	off += copy(buf[off:], meta.data)
	off += copy(buf[off:], code.data)
	copy(buf[off:], impl.data)

	tmp := file + "." + randomTmpSuffix() + ".tmp"
	f, err := os.OpenFile(tmp, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return false
	}
	_, wErr := f.Write(buf)
	cErr := f.Close()
	if wErr != nil || cErr != nil {
		_ = os.Remove(tmp)
		return false
	}
	if err := os.Rename(tmp, file); err != nil {
		_ = os.Remove(tmp)
		return false
	}
	return true
}

type parsedHeader struct {
	headerLen int64
	metaLen   int64
	codeLen   int64
	implLen   int64
	metaSha   [32]byte
	codeSha   [32]byte
	implSha   [32]byte
}

func readAndCheckHeader(f *os.File, key string, modName string) (parsedHeader, bool) {
	var h parsedHeader
	info, err := f.Stat()
	if err != nil || !info.Mode().IsRegular() {
		return h, false
	}
	expectedHeaderLen := int64(len(cacheV1Magic) + 64 + 4 + len(modName) + 12 + 96)
	if info.Size() < expectedHeaderLen {
		return h, false
	}
	hdr := make([]byte, expectedHeaderLen)
	if _, err := io.ReadFull(f, hdr); err != nil {
		return h, false
	}
	off := 0
	if string(hdr[off:off+len(cacheV1Magic)]) != cacheV1Magic {
		return h, false
	}
	off += len(cacheV1Magic)
	if string(hdr[off:off+64]) != key {
		return h, false
	}
	off += 64
	nameLen := int(binary.LittleEndian.Uint32(hdr[off : off+4]))
	off += 4
	if nameLen != len(modName) || string(hdr[off:off+nameLen]) != modName {
		return h, false
	}
	off += nameLen
	h.metaLen = int64(binary.LittleEndian.Uint32(hdr[off : off+4]))
	h.codeLen = int64(binary.LittleEndian.Uint32(hdr[off+4 : off+8]))
	h.implLen = int64(binary.LittleEndian.Uint32(hdr[off+8 : off+12]))
	off += 12
	copy(h.metaSha[:], hdr[off:off+32])
	copy(h.codeSha[:], hdr[off+32:off+64])
	copy(h.implSha[:], hdr[off+64:off+96])
	h.headerLen = expectedHeaderLen
	if h.headerLen+h.metaLen+h.codeLen+h.implLen != info.Size() {
		return h, false
	}
	return h, true
}

func loadSection(dir string, key string, modName string, which int) *BinBytes {
	file, ok := cacheFilePath(dir, key)
	if !ok {
		return &BinBytes{ok: false}
	}
	f, err := os.Open(file)
	if err != nil {
		return &BinBytes{ok: false}
	}
	defer f.Close()
	h, ok := readAndCheckHeader(f, key, modName)
	if !ok {
		return &BinBytes{ok: false}
	}
	var offset, length int64
	var expected [32]byte
	switch which {
	case 0:
		offset, length, expected = h.headerLen, h.metaLen, h.metaSha
	case 1:
		offset, length, expected = h.headerLen+h.metaLen, h.codeLen, h.codeSha
	default:
		offset, length, expected = h.headerLen+h.metaLen+h.codeLen, h.implLen, h.implSha
	}
	if offset != h.headerLen {
		if _, err := f.Seek(offset, io.SeekStart); err != nil {
			return &BinBytes{ok: false}
		}
	}
	buf := make([]byte, length)
	if _, err := io.ReadFull(f, buf); err != nil {
		return &BinBytes{ok: false}
	}
	sum := sha256.Sum256(buf)
	if !bytes.Equal(sum[:], expected[:]) {
		return &BinBytes{ok: false}
	}
	return &BinBytes{ok: true, data: buf}
}

func LoadCacheMeta(dir, key, modName string) *BinBytes { return loadSection(dir, key, modName, 0) }
func LoadCacheCode(dir, key, modName string) *BinBytes { return loadSection(dir, key, modName, 1) }
func LoadCacheImpl(dir, key, modName string) *BinBytes { return loadSection(dir, key, modName, 2) }

func RemoveCacheFile(dir string, key string) {
	if file, ok := cacheFilePath(dir, key); ok {
		_ = os.Remove(file)
	}
}

func ReadBinFile(path string) *BinBytes {
	data, err := os.ReadFile(path)
	if err != nil {
		return &BinBytes{ok: false}
	}
	hdrLen := len(binBlobMagic) + 32
	if len(data) < hdrLen || string(data[:len(binBlobMagic)]) != binBlobMagic {
		return &BinBytes{ok: false}
	}
	payload := data[hdrLen:]
	sum := sha256.Sum256(payload)
	if !bytes.Equal(sum[:], data[len(binBlobMagic):hdrLen]) {
		return &BinBytes{ok: false}
	}
	return &BinBytes{ok: true, data: payload}
}

func WriteBinFileAtomic(file string, b *BinBytes) bool {
	if !BinBytesOk(b) {
		return false
	}
	if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
		return false
	}
	sum := sha256.Sum256(b.data)
	buf := make([]byte, len(binBlobMagic)+32+len(b.data))
	off := copy(buf, binBlobMagic)
	off += copy(buf[off:], sum[:])
	copy(buf[off:], b.data)
	tmp := file + "." + randomTmpSuffix() + ".tmp"
	f, err := os.OpenFile(tmp, os.O_WRONLY|os.O_CREATE|os.O_EXCL, 0o644)
	if err != nil {
		return false
	}
	_, wErr := f.Write(buf)
	cErr := f.Close()
	if wErr != nil || cErr != nil {
		_ = os.Remove(tmp)
		return false
	}
	if err := os.Rename(tmp, file); err != nil {
		_ = os.Remove(tmp)
		return false
	}
	return true
}

func FileMatchesSha256(path string, expectedHex string) bool {
	if !validHex64(expectedHex) {
		return false
	}
	info, err := os.Lstat(path)
	if err != nil || !info.Mode().IsRegular() {
		return false
	}
	data, err := os.ReadFile(path)
	if err != nil {
		return false
	}
	sum := sha256.Sum256(data)
	return hex.EncodeToString(sum[:]) == expectedHex
}

func Sha256Utf8(s string) string {
	sum := sha256.Sum256([]byte(s))
	return hex.EncodeToString(sum[:])
}

func Sha256BinBytes(b *BinBytes) string {
	if b == nil || !b.ok {
		return ""
	}
	sum := sha256.Sum256(b.data)
	return hex.EncodeToString(sum[:])
}

func ExeFingerprint() string {
	exe, err := os.Executable()
	if err != nil {
		return ""
	}
	if resolved, err := filepath.EvalSymlinks(exe); err == nil {
		exe = resolved
	}
	info, err := os.Stat(exe)
	if err != nil {
		return exe
	}
	return exe + ":" + strconv.FormatInt(info.Size(), 10) + ":" + strconv.FormatInt(info.ModTime().UnixNano(), 10)
}

func FileStamp(path string) string {
	info, err := os.Stat(path)
	if err != nil || !info.Mode().IsRegular() {
		return ""
	}
	return strconv.FormatInt(info.Size(), 10) + ":" + strconv.FormatInt(info.ModTime().UnixNano(), 10)
}

func NewLiveState() *LiveState {
	return &LiveState{
		impls:  make(map[string]map[string]string, 256),
		ifaces: make(map[string]string, 256),
		hits:   make(map[string]struct{}, 256),
	}
}

func FreezeLiveState(st *LiveState) {
	st.mu.Lock()
	st.frozen.Store(true)
	st.mu.Unlock()
}

func SetOwnerImplHashes(st *LiveState, owner string, keys []string, hashes []string) {
	m := make(map[string]string, len(keys))
	for i := 0; i < len(keys) && i < len(hashes); i++ {
		m[keys[i]] = hashes[i]
	}
	st.mu.Lock()
	st.impls[owner] = m
	st.mu.Unlock()
}

func LookupImplHash(st *LiveState, owner string, ident string) string {
	if st.frozen.Load() {
		if m := st.impls[owner]; m != nil {
			return m[ident]
		}
		return ""
	}
	st.mu.RLock()
	m := st.impls[owner]
	var h string
	if m != nil {
		h = m[ident]
	}
	st.mu.RUnlock()
	return h
}

func SetOwnerIfaceHash(st *LiveState, owner string, hash string) {
	st.mu.Lock()
	st.ifaces[owner] = hash
	st.mu.Unlock()
}

func LookupIfaceHash(st *LiveState, owner string) string {
	if st.frozen.Load() {
		return st.ifaces[owner]
	}
	st.mu.RLock()
	h := st.ifaces[owner]
	st.mu.RUnlock()
	return h
}

func RecordHit(st *LiveState, modName string) {
	st.mu.Lock()
	st.hits[modName] = struct{}{}
	st.mu.Unlock()
}

func WasHit(st *LiveState, modName string) bool {
	st.mu.RLock()
	_, ok := st.hits[modName]
	st.mu.RUnlock()
	return ok
}

func NewImplMemo() *ImplMemo {
	return &ImplMemo{slots: make(map[string]*memoSlot, 64)}
}

func GetOrLoadImpl[A any](m *ImplMemo, key string, loader func() func() A) func() A {
	return func() A {
		m.mu.Lock()
		slot, exists := m.slots[key]
		if exists {
			m.mu.Unlock()
			<-slot.done
			if slot.panicVal != nil {
				panic(slot.panicVal)
			}
			return slot.val.(A)
		}
		slot = &memoSlot{done: make(chan struct{})}
		m.slots[key] = slot
		m.mu.Unlock()

		defer func() {
			if r := recover(); r != nil {
				slot.panicVal = r
				m.mu.Lock()
				delete(m.slots, key)
				m.mu.Unlock()
				close(slot.done)
				panic(r)
			}
			close(slot.done)
		}()

		res := loader()()
		slot.val = res
		return res
	}
}
