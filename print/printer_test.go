package print_test

import (
	"bytes"
	"io/ioutil"
	"reflect"
	"testing"

	"github.com/stretchr/testify/assert"
	"github.com/stretchr/testify/require"

	groq "github.com/sanity-io/go-groq"
	"github.com/sanity-io/go-groq/ast"
	"github.com/sanity-io/go-groq/parser"
	"github.com/sanity-io/go-groq/print"
	"github.com/sanity-io/litter"
)

func TestPrettyPrint(t *testing.T) {
	groq, err := ioutil.ReadFile("big.groq")
	require.NoError(t, err)

	origAST, err := parse(string(groq))
	require.NoError(t, err)

	var buf bytes.Buffer
	require.NoError(t, print.PrettyPrint(origAST, &buf))

	newAST, err := parse(string(buf.Bytes()))
	require.NoError(t, err)

	// Remove position information
	origAST = simplifyGroups(removePositions(origAST))
	newAST = simplifyGroups(removePositions(newAST))

	assert.EqualValues(t, litter.Sdump(origAST), litter.Sdump(newAST))
}

func TestParseSpecialAttrs(t *testing.T) {
	groqPretty := `*[_type == "foo"] {
  "out1": @["true"],
  "out2": @["01g"],
  "out3": @["Hello World"]
}`

	parsed, err := parse(groqPretty)
	require.NoError(t, err)

	parsedStr, err := print.Stringify(parsed, true, false)
	require.NoError(t, err)

	assert.EqualValues(t, groqPretty, parsedStr)
}

func TestPrintRoundTrip(t *testing.T) {
	tests := []struct {
		name  string
		query string
	}{
		{"quote", `s == "\""`},
		{"backslash", `s == "\\"`},
		{"multiple backslashes", `s == "\\\\"`},
		{"newline", `s == "line\nbreak"`},
		{"tab", `s == "left\tright"`},
		{"nul", `s == "\u0000"`},
		{"unicode", `s == "Grüße 世界 👋"`},
		{"subtraction left", `(a - b) - c`},
		{"subtraction right", `a - (b - c)`},
		{"addition left", `(a + b) + c`},
		{"addition right", `a + (b + c)`},
		{"multiplication left", `(a * b) * c`},
		{"multiplication right", `a * (b * c)`},
		{"division left", `(a / b) / c`},
		{"division right", `a / (b / c)`},
		{"modulo left", `(a % b) % c`},
		{"modulo right", `a % (b % c)`},
		{"comparison left", `(a < b) < c`},
		{"comparison right", `a < (b < c)`},
		{"exponentiation left", `(a ** b) ** c`},
		{"exponentiation right", `a ** (b ** c)`},
		{"mixed addition and subtraction", `a + (b - c)`},
		{"mixed multiplication and division", `a * (b / c)`},
		{"mixed comparisons", `a == (b != c)`},
		{"and right", `a && (b && c)`},
		{"or right", `a || (b || c)`},
		{"lower precedence left", `(a + b) * c`},
		{"lower precedence right", `a * (b + c)`},
		{"hyphenated attribute", `@["a-b"]`},
		{"dotted attribute", `@["a.b"]`},
		{"parameter-like attribute", `@["$name"]`},
		{"dollar in attribute", `@["a$b"]`},
		{"empty attribute", `@[""]`},
		{"unicode attribute", `@["é"]`},
		{"keyword attribute", `@["true"]`},
		{"attribute with space", `@["Hello World"]`},
	}

	for _, tt := range tests {
		for _, pretty := range []bool{false, true} {
			mode := "compact"
			if pretty {
				mode = "pretty"
			}
			t.Run(tt.name+"/"+mode, func(t *testing.T) {
				original, err := parse(tt.query)
				require.NoError(t, err)

				printed, err := print.Stringify(original, pretty, false)
				require.NoError(t, err)
				reparsed, err := parse(printed)
				require.NoError(t, err, printed)

				// Ensure we ignore changed source offsets and redundant groups when comparing AST meaning.
				original = simplifyGroups(removePositions(original))
				reparsed = simplifyGroups(removePositions(reparsed))
				assert.EqualValues(t, litter.Sdump(original), litter.Sdump(reparsed), printed)
			})
		}
	}
}

func removePositions(expr ast.Expression) ast.Expression {
	return ast.Transform(expr, func(e ast.Expression) ast.Expression {
		v := reflect.ValueOf(e).Elem()
		p := v.FieldByName("Pos")
		p.Set(reflect.ValueOf(ast.Position{}))

		n := reflect.New(v.Type())
		n.Elem().Set(v)
		return n.Interface().(ast.Expression)
	})
}

func parse(groq string) (ast.Expression, error) {
	e, err := parser.Parse(groq, parser.WithParamNodes())
	if err != nil {
		return nil, err
	}
	return e, nil
}

func simplifyGroups(expr ast.Expression) ast.Expression {
	return ast.Transform(expr, func(e ast.Expression) ast.Expression {
		if g, ok := e.(*ast.Group); ok {
			// The group expression is for terminating array traversal; don't group if not necessary
			if !ast.Contains(g.Expression, func(e ast.Expression) bool {
				_, ok := e.(*ast.ArrayTraversal)
				return ok
			}) {
				return g.Expression
			}
		}
		return e
	})
}

// TestPrintCustomFunctionDefinitions checks that a query defining custom
// functions prints with the definitions its calls use, so the output is a
// query that runs on its own.
func TestPrintCustomFunctionDefinitions(t *testing.T) {
	tests := []struct {
		name, query, want string
		paramNodes        bool
	}{
		{
			name:  "one definition",
			query: `fn custom::name($x) = $x{name}; custom::name(*[_id == "a"][0])`,
			want:  `fn custom::name($x) = $x {name}; custom::name(*[_id == "a"][0])`,
		},
		{
			name:       "one definition, with param nodes",
			query:      `fn custom::name($x) = $x{name}; custom::name(*[_id == $id][0])`,
			want:       `fn custom::name($x) = $x {name}; custom::name(*[_id == $id][0])`,
			paramNodes: true,
		},
		{
			name:  "unused definition",
			query: `fn a::f($x) = $x{name}; fn a::unused($x) = $x{title}; a::f(@)`,
			want:  `fn a::f($x) = $x {name}; a::f(@)`,
		},
		{
			name:  "built-in namespaced function",
			query: `string::startsWith(name, "a")`,
			want:  `string::startsWith(name, "a")`,
		},
		{
			name:  "function defined twice prints the last definition",
			query: `fn a::f($x) = $x{name}; fn a::f($x) = $x{title}; a::f(@)`,
			want:  `fn a::f($x) = $x {title}; a::f(@)`,
		},
		{
			name:  "definition called directly and through another prints once",
			query: `fn a::f($x) = $x{name}; fn a::g($x) = a::f($x); [a::f(@), a::g(@)]`,
			want:  `fn a::f($x) = $x {name}; fn a::g($x) = a::f($x); [a::f(@), a::g(@)]`,
		},
		{
			name:  "redundant parentheses in the body",
			query: `fn a::f($x) = ($x{name}); a::f(@)`,
			want:  `fn a::f($x) = $x {name}; a::f(@)`,
		},
		{
			name:  "self-recursive definition",
			query: `fn a::f($x) = a::f($x); a::f(@)`,
			want:  `fn a::f($x) = a::f($x); a::f(@)`,
		},
		{
			name:  "mutually recursive definitions",
			query: `fn a::f($x) = a::g($x); fn a::g($x) = a::f($x); a::f(@)`,
			want:  `fn a::f($x) = a::g($x); fn a::g($x) = a::f($x); a::f(@)`,
		},
	}
	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			options := []parser.Option{parser.WithFunctions(map[ast.FunctionID]*ast.FunctionDefinition{})}
			if tt.paramNodes {
				options = append(options, parser.WithParamNodes())
			}
			expr, err := parser.Parse(tt.query, options...)
			require.NoError(t, err)

			printed, err := print.Stringify(expr, false, false)
			require.NoError(t, err)
			assert.Equal(t, tt.want, printed)
		})
	}
}

// TestPrintCustomFunctionsRoundTrip checks that printing a query with custom
// functions and parsing the output gives the same query and definitions.
func TestPrintCustomFunctionsRoundTrip(t *testing.T) {
	tests := []struct {
		name  string
		query string
	}{
		{"one definition", `fn custom::name($x) = $x{name}; custom::name(*[_id == "a"][0])`},
		{"several definitions", `fn a::f($x) = $x{name}; fn b::g($y) = $y->{title}; [a::f(@), b::g(@)]`},
		{"definition calling an earlier one", `fn a::f($x) = $x{name}; fn a::g($x) = $x{"f": a::f(@)}; a::g(*[0])`},
		{"definition calling a later one", `fn a::g($x) = $x{"f": a::f(@)}; fn a::f($x) = $x{name}; a::g(*[0])`},
		{"array body", `fn a::f($x) = $x[]{name}; a::f(*[_type == "post"])`},
		{"dereferencing body", `fn a::f($x) = $x->{name}; a::f(author)`},
		{"multi-byte literals", `fn custom::label($x) = $x{"label": "Grüße 世界 👋"}; custom::label(*[name == "é"][0])`},
		{"definition called directly and through another", `fn a::f($x) = $x{name}; fn a::g($x) = a::f($x); [a::f(@), a::g(@)]`},
		{"self-recursive definition", `fn a::f($x) = $x{"child": a::f($x.child)}; a::f(@)`},
		{"mutually recursive definitions", `fn a::f($x) = a::g($x); fn a::g($x) = $x{"f": a::f($x)}; a::f(@)`},
		{"query parameter", `fn a::f($x) = $x{name}; a::f(*[_id == $id][0])`},
	}

	for _, tt := range tests {
		for _, pretty := range []bool{false, true} {
			mode := "compact"
			if pretty {
				mode = "pretty"
			}
			for _, paramNodes := range []bool{false, true} {
				name := tt.name + "/" + mode
				if paramNodes {
					name += "/param nodes"
				}
				t.Run(name, func(t *testing.T) {
					parse := func(query string, definitions map[ast.FunctionID]*ast.FunctionDefinition) (ast.Expression, error) {
						options := []parser.Option{parser.WithFunctions(definitions)}
						if paramNodes {
							options = append(options, parser.WithParamNodes())
						} else {
							options = append(options, parser.WithParams(groq.Params{"id": "a"}))
						}
						return parser.Parse(query, options...)
					}
					definitions := map[ast.FunctionID]*ast.FunctionDefinition{}
					original, err := parse(tt.query, definitions)
					require.NoError(t, err)

					printed, err := print.Stringify(original, pretty, false)
					require.NoError(t, err)
					reparsedDefinitions := map[ast.FunctionID]*ast.FunctionDefinition{}
					reparsed, err := parse(printed, reparsedDefinitions)
					require.NoError(t, err, printed)

					assert.True(t, original.Equal(reparsed), printed)
					require.Len(t, reparsedDefinitions, len(definitions), printed)
					for id, definition := range definitions {
						reparsedDefinition := reparsedDefinitions[id]
						require.NotNil(t, reparsedDefinition, "%s missing from %s", id, printed)
						assert.True(t, definition.Body.Equal(reparsedDefinition.Body), printed)
						require.Len(t, reparsedDefinition.Parameters, len(definition.Parameters), printed)
						for i, parameter := range definition.Parameters {
							assert.Equal(t, parameter.Name, reparsedDefinition.Parameters[i].Name, printed)
						}
					}
				})
			}
		}
	}
}

func TestPrintFunctionParamWithoutDefinition(t *testing.T) {
	_, err := print.Stringify(&ast.FunctionParam{}, false, false)
	assert.Error(t, err)
}

// TestPrintTransformedQueryPrintsDefinitionsAsParsed checks that transforming
// a query leaves the definitions it calls as parsed, so the printed definitions
// are the ones in the WithFunctions map, which the query runs with.
func TestPrintTransformedQueryPrintsDefinitionsAsParsed(t *testing.T) {
	definitions := map[ast.FunctionID]*ast.FunctionDefinition{}
	expr, err := parser.Parse(`fn a::f($x) = $x[_type == "post"]{name}; a::f(*[_type == "post"])`, parser.WithFunctions(definitions))
	require.NoError(t, err)

	// Rewrite "post" to "page" wherever Transform visits: the query, not the body.
	transformed := ast.Transform(expr, func(e ast.Expression) ast.Expression {
		if s, ok := e.(*ast.StringLiteral); ok && s.Value == "post" {
			return &ast.StringLiteral{Pos: s.Pos, Value: "page"}
		}
		return e
	})
	printed, err := print.Stringify(transformed, false, false)
	require.NoError(t, err)
	assert.Contains(t, printed, `a::f(*[_type == "page"])`)

	reparsedDefinitions := map[ast.FunctionID]*ast.FunctionDefinition{}
	reparsed, err := parser.Parse(printed, parser.WithFunctions(reparsedDefinitions))
	require.NoError(t, err, printed)
	assert.True(t, transformed.Equal(reparsed), printed)
	id := ast.FunctionID{Namespace: "a", Name: "f"}
	require.Contains(t, reparsedDefinitions, id, printed)
	assert.True(t, definitions[id].Body.Equal(reparsedDefinitions[id].Body), printed)
}

// TestPrintFunctionParamValuePrintsName checks that a FunctionParam value, not
// a pointer, prints as $name like a pointer does.
func TestPrintFunctionParamValuePrintsName(t *testing.T) {
	var printed string
	var err error
	require.NotPanics(t, func() {
		printed, err = print.Stringify(ast.FunctionParam{Definition: &ast.FunctionParamDefinition{Name: "x"}}, false, false)
	})
	require.NoError(t, err)
	assert.Equal(t, "$x", printed)
}
