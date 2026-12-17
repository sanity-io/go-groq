package parser_test

import (
	"encoding/json"
	"fmt"
	"reflect"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	"github.com/sanity-io/go-groq/ast"
	"github.com/sanity-io/go-groq/parser"
	"github.com/sanity-io/go-groq/print"
	"github.com/sanity-io/litter"
)

// TestParseRecursiveFunctionsCyclicTreeIsUsable checks that the cycle a
// recursive custom function makes through FunctionCall.Definition doesn't stop
// the tree being dumped, marshalled, compared, walked, transformed or printed.
func TestParseRecursiveFunctionsCyclicTreeIsUsable(t *testing.T) {
	queries := map[string]string{
		"self-recursive":     `fn a::f($x) = $x{"child": a::f($x.child)}; a::f(@)`,
		"mutually recursive": `fn a::f($x) = a::g($x); fn a::g($x) = $x{"f": a::f($x)}; a::f(@)`,
	}
	for name, query := range queries {
		t.Run(name, func(t *testing.T) {
			parse := func() ast.Expression {
				expr, err := parser.Parse(query, parser.WithFunctions(map[ast.FunctionID]*ast.FunctionDefinition{}))
				require.NoError(t, err)
				return expr
			}
			expr, other := parse(), parse()

			call, ok := expr.(*ast.FunctionCall)
			require.True(t, ok, "got %T", expr)
			require.True(t, callsBack(call.Definition), "expected a cycle through FunctionCall.Definition")

			assert.NotEmpty(t, litter.Sdump(expr))
			assert.NotEmpty(t, litter.Options{HomePackage: "ast", Compact: true}.Sdump(expr))
			assert.NotEmpty(t, fmt.Sprintf("%v %+v %#v", expr, expr, expr))
			_, err := json.Marshal(expr)
			assert.NoError(t, err)
			assert.True(t, reflect.DeepEqual(expr, other))
			assert.True(t, expr.Equal(other))
			assert.True(t, ast.Walk(expr, func(ast.Expression) bool { return true }))
			assert.True(t, expr.Equal(ast.Transform(expr, func(e ast.Expression) ast.Expression { return e })))
			_, err = print.Stringify(expr, false, false)
			assert.NoError(t, err)
		})
	}
}

// callsBack reports whether definition's body calls definition again, directly
// or through other definitions.
func callsBack(definition *ast.FunctionDefinition) bool {
	found := false
	seen := map[*ast.FunctionDefinition]bool{}
	pending := []*ast.FunctionDefinition{definition}
	for len(pending) > 0 {
		next := pending[0]
		pending = pending[1:]
		if seen[next] {
			continue
		}
		seen[next] = true
		ast.Walk(next.Body, func(e ast.Expression) bool {
			if call, ok := e.(*ast.FunctionCall); ok && call.Definition != nil {
				found = found || call.Definition == definition
				pending = append(pending, call.Definition)
			}
			return true
		})
	}
	return found
}
