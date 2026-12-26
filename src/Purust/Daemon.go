package Purust_Daemon

import "os"

type DaemonServer struct{}
type DaemonConn struct{}
type DaemonLatch struct {
	ok  bool
	err string
}

type StartResult struct {
	AlreadyRunning bool
	Message        string
	Ok             bool
}

type StopResult struct {
	Message    string
	Ok         bool
	WasRunning bool
}

type StatusResult struct {
	Message string
	Running bool
}

type ClientBuildResult struct {
	ExitCode int
	Fallback bool
}

type BindServerResult struct {
	Error  string
	Ok     bool
	Server *DaemonServer
}

type DaemonReq struct {
	Args     []string
	Conn     *DaemonConn
	Cwd      string
	EnvPairs []string
	Kind     string
}

type CaptureResult struct {
	ExitCode int
	Stderr   string
	Stdout   string
}

type LatchResult struct {
	Error string
	Ok    bool
}

var IsDaemonSupported = false

func DaemonEnvEnabled() bool { return false }

func IsInteractiveStderr() bool { return false }

func ExitProcessArena() {}

func CurrentWorkingDir() string {
	cwd, err := os.Getwd()
	if err != nil {
		return "."
	}
	return cwd
}

func DefaultSocketPath() string { return "" }

func DaemonStart(_ string) StartResult {
	return StartResult{Ok: false, AlreadyRunning: false, Message: "purust daemon requires the native Rust Unix binary"}
}

func DaemonStop(_ string) StopResult {
	return StopResult{Ok: true, WasRunning: false, Message: "purust daemon not running"}
}

func DaemonStatus(_ string) StatusResult {
	return StatusResult{Running: false, Message: "purust daemon not running"}
}

func DaemonClientBuild(_ string, _ []string) ClientBuildResult {
	return ClientBuildResult{Fallback: true, ExitCode: 0}
}

func DaemonBind(_ string) BindServerResult {
	return BindServerResult{Ok: false, Error: "purust daemon requires the native Rust Unix binary", Server: &DaemonServer{}}
}

func DaemonAccept(_ *DaemonServer) DaemonReq {
	return DaemonReq{Kind: "eof", Conn: &DaemonConn{}}
}

func DaemonReplyStatus(_ *DaemonConn, _ *DaemonServer, _ int) {}
func DaemonReplyStop(_ *DaemonConn)                           {}
func DaemonReplyBuild(_ *DaemonConn, _ int, _ string, _ string) {
}
func DaemonCloseServer(_ *DaemonServer) {}

func RunCapturedInDirImpl(_ string, _ []string, _ func() int) CaptureResult {
	return CaptureResult{ExitCode: 1, Stderr: "[purust] error: daemon requires the native Rust Unix binary\n"}
}

func NewLatch() *DaemonLatch { return &DaemonLatch{ok: true} }

func SignalLatch(l *DaemonLatch, isErr bool, errMsg string) {
	l.ok = !isErr
	l.err = errMsg
}

func WaitLatch(l *DaemonLatch) LatchResult {
	return LatchResult{Ok: l.ok, Error: l.err}
}

func ExitWithCode(code int) {
	os.Exit(code)
}
