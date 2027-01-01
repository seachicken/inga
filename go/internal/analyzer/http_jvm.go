package analyzer

import "github.com/seachicken/inga/go/internal/ast"

type jvmHTTPAdapter struct {
	routes func(*ast.Node, []Symbol)
	calls  func(*ast.Node, []Symbol) []HTTPCall
}

var jvmHTTPAdapters = []jvmHTTPAdapter{{routes: attachSpringRoutes, calls: springClientCalls}, {calls: springExchangeCalls}}

func analyzeJVMHTTP(root *ast.Node, result *Analysis) {
	result.SpringHTTPGroups = springHTTPGroups(root)
	for _, adapter := range jvmHTTPAdapters {
		if adapter.routes != nil {
			adapter.routes(root, result.Symbols)
		}
		if adapter.calls != nil {
			result.HTTPCalls = append(result.HTTPCalls, adapter.calls(root, result.Symbols)...)
		}
	}
}
