#include <cctype>
#include <cerrno>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstring>

template <typename T> class Array {
public:
  Array() = default;

  ~Array() {
    delete[] m_data;
  }

  void push(T x) {
    reserve(m_size + 1);
    m_data[m_size] = x;
    m_size++;
  }

  void push(std::size_t n, T const *v) {
    reserve(m_size + n);

    if (v) {
      memcpy(m_data + m_size, v, n * sizeof(T));
    }

    m_size += n;
  }

  void pop() {
    m_size--;
  }

  auto pop(T *o) -> bool {
    if (m_size > 0) {
      *o = m_data[m_size - 1];
      m_size--;
      return true;
    }

    return false;
  }

  auto size() const -> std::size_t {
    return m_size;
  }

  auto capacity() const -> std::size_t {
    return m_capacity;
  }

  auto data() const -> T * {
    return m_data;
  }

  void reserve(std::size_t tgt) {
    if (m_capacity > tgt) {
      return;
    }

    if (m_capacity == 0) {
      m_capacity = 1;
    }

    auto newcap = m_capacity;
    while (newcap < tgt) {
      newcap *= 2;
    }

    auto *newdata = new T[newcap]();

    if (m_data != nullptr) {
      std::memcpy(newdata, m_data, m_capacity * sizeof(T));
      delete[] m_data;
    }

    m_data = newdata;
    m_capacity = newcap;
  }

  auto operator[](std::size_t ix) -> T & {
    return m_data[ix];
  }

  auto operator[](std::size_t ix) const -> T const & {
    return m_data[ix];
  }

private:
  std::size_t m_size = 0, m_capacity = 0;
  T *m_data = nullptr;
};

using ByteArray = Array<std::uint8_t>;

#define X_TOKEN(X)                                                             \
  X(Eof, "<eof>")                                                              \
  X(Whitespace, "<ws>")                                                        \
  X(Error, "<err>")                                                            \
  X(Identifier, "<id>")                                                        \
  X(Comment, "<comment>")                                                      \
  X(String, "<str>")                                                           \
  X(Char, "<chr>")                                                             \
  X(Int, "<int>")                                                              \
  X(Float, "<float>")                                                          \
  X(Plus, "+")                                                                 \
  X(Dash, "-")                                                                 \
  X(Star, "*")                                                                 \
  X(Slash, "/")                                                                \
  X(Lt, "<")                                                                   \
  X(Gt, ">")                                                                   \
  X(Leq, "<=")                                                                 \
  X(Geq, ">")                                                                  \
  X(Neq, "!=")                                                                 \
  X(Eq, "=")                                                                   \
  X(Shl, "<<")                                                                 \
  X(Shr, ">>")                                                                 \
  X(And, "&")                                                                  \
  X(Or, "|")                                                                   \
  X(Xor, "^")                                                                  \
  X(Not, "!")                                                                  \
  X(LParen, "(")                                                               \
  X(RParen, ")")                                                               \
  X(LBrac, "[")                                                                \
  X(RBrac, "]")                                                                \
  X(LCurl, "{")                                                                \
  X(RCurl, "}")                                                                \
  X(Dot, ".")                                                                  \
  X(Comma, ",")                                                                \
  X(Colon, ":")                                                                \
  X(Semicolon, ";")                                                            \
  X(Hash, "#")                                                                 \
  X(Module, "module")                                                          \
  X(Sig, "sig")                                                                \
  X(Import, "import")                                                          \
  X(Type, "type")                                                              \
  X(Let, "let")                                                                \
  X(Mut, "mut")                                                                \
  X(Const, "const")                                                            \
  X(Match, "match")                                                            \
  X(Using, "using")                                                            \
  X(Set, "set")                                                                \
  X(Label, "label")                                                            \
  X(Break, "break")                                                            \
  X(As, "as")                                                                  \
  X(Pass, "pass")                                                              \
  X(Fn, "fn")                                                                  \
  X(Extends, "extends")                                                        \
  X(Self, "self")                                                              \
  X(Defer, "defer")                                                            \
  X(While, "while")                                                            \
  X(In, "in")                                                                  \
  X(Sub, "sub")

struct Token {
  Token() : tag(Eof), start(0), end(0) {
  }

#define X_TOKEN_DEF(E, _S) E,
  enum Tag {
    X_TOKEN(X_TOKEN_DEF)
  } tag;
#undef X_TOKEN_DEF
  union {
    uint64_t integer;
    double floating;
  } extra;

  std::size_t start, end;

  auto size() const -> std::size_t {
    return end - start;
  }
};

#define X_TOKENS(X)                                                            \
  X(Token::Module, "module")                                                   \
  X(Token::Sig, "sig")                                                         \
  X(Token::Import, "import")                                                   \
  X(Token::Type, "type")                                                       \
  X(Token::Let, "let")                                                         \
  X(Token::Mut, "mut")                                                         \
  X(Token::Const, "const")                                                     \
  X(Token::Match, "match")                                                     \
  X(Token::Using, "using")                                                     \
  X(Token::Set, "set")                                                         \
  X(Token::Label, "label")                                                     \
  X(Token::Break, "break")                                                     \
  X(Token::As, "as")                                                           \
  X(Token::Pass, "pass")                                                       \
  X(Token::Fn, "fn")                                                           \
  X(Token::Extends, "extends")                                                 \
  X(Token::Self, "self")                                                       \
  X(Token::Defer, "defer")                                                     \
  X(Token::While, "while")                                                     \
  X(Token::In, "in")                                                           \
  X(Token::Sub, "sub")

template <typename L, typename R> struct Pair {
  L left;
  R right;
};

struct UnknownCharacterExn {
  std::size_t at;
  char what;
};

constexpr auto fnv(std::size_t n, uint8_t const *b) -> std::uint64_t {
  uint8_t const *bytes = b;
  uint64_t state = 0xcbf29ce484222325ull;

  for (size_t i = 0; i < n; i++) {
    state ^= bytes[i];
    state *= 0x00000100000001b3ull;
  }

  return state;
}

class Lexer {
public:
  Lexer() = delete;
  Lexer(char const *text) : m_text(text), m_head(text) {
  }

  auto next() -> Token::Tag {
    step();

    if (skip_whitespace) {
      while (m_last.tag == Token::Whitespace or m_last.tag == Token::Comment) {
        step();
      }
    }

    if (reporting) {
      std::printf("got: %d (%.*s)\n", m_last.tag,
                  static_cast<int>(m_last.size()), m_text + m_last.start);
    }

    return m_last.tag;
  }

  auto get_position() const -> std::size_t {
    return static_cast<std::size_t>(m_head - m_text);
  }

  auto set_position(std::size_t s) {
    m_head = m_text + s;
  }

  auto last() const -> Token const & {
    return m_last;
  }

  auto data() const -> char const * {
    return m_text;
  }

  bool skip_whitespace = false, reporting = false;

private:
  void step() {
    m_last = Token{};
    m_last.start = get_position();

    if (*m_head == 0) {
      m_last.tag = Token::Eof;
      m_last.end = m_last.start;
      return;
    }

    if (std::isspace(*m_head)) {
      m_last.tag = Token::Whitespace;

      while (std::isspace(*m_head)) {
        m_head++;
      }

      m_last.end = get_position();
      return;
    }

#define X_P1(X)                                                                \
  X('=', Eq)                                                                   \
  X(',', Comma)                                                                \
  X('.', Dot)                                                                  \
  X(':', Colon)                                                                \
  X(';', Semicolon)                                                            \
  X('(', LParen)                                                               \
  X('[', LBrac)                                                                \
  X('{', LCurl)                                                                \
  X(')', RParen)                                                               \
  X(']', RBrac)                                                                \
  X('}', RCurl)                                                                \
  X('+', Plus)                                                                 \
  X('-', Dash)                                                                 \
  X('*', Star)                                                                 \
  X('/', Slash)                                                                \
  X('&', And)                                                                  \
  X('|', Or)                                                                   \
  X('^', Xor)                                                                  \
  X('#', Hash)

#define X(C, T)                                                                \
  case C:                                                                      \
    m_last.tag = Token::T;                                                     \
    break;
    if (std::ispunct(*m_head)) {
      switch (*m_head) {
        X_P1(X)
#undef X

      case '!':
        m_last.tag = Token::Not;

        if (*(m_head + 1) == '=') {
          m_head++;
          m_last.tag = Token::Shl;
        }

        break;

      case '<':
        m_last.tag = Token::Lt;

        if (*(m_head + 1) == '<') {
          m_head++;
          m_last.tag = Token::Shl;
        }

        if (*(m_head + 1) == '=') {
          m_head++;
          m_last.tag = Token::Leq;
        }

        break;

      case '>':
        m_last.tag = Token::Gt;

        if (*(m_head + 1) == '>') {
          m_head++;
          m_last.tag = Token::Shr;
        }

        if (*(m_head + 1) == '=') {
          m_head++;
          m_last.tag = Token::Geq;
        }

        break;

      default:
        break;
      }

      if (m_last.tag != Token::Eof) {
        m_head++;
        m_last.end = get_position();
        return;
      }
    }

    if (std::isdigit(*m_head)) {
      m_last.extra.integer = -1;

      m_last.tag = Token::Int;

      while (std::isdigit(*m_head) or *m_head == '_') {
        m_head++;
      }

      m_last.end = get_position();
      return;
    }

    if (std::isalpha(*m_head) or *m_head == '_') {
      m_last.tag = Token::Identifier;

      while (std::isalnum(*m_head) or *m_head == '_' or *m_head == '-') {
        m_head++;
      }

      if (*m_head == '#' or *m_head == '?' or *m_head == '!') {
        m_head++;
      }

      m_last.end = get_position();

      auto hash = fnv(m_last.size(),
                      reinterpret_cast<uint8_t const *>(m_text + m_last.start));

#define F(T, S) {fnv(sizeof(S) - 1, reinterpret_cast<uint8_t const *>(S)), T},
      Pair<uint64_t, Token::Tag> sel[] = {X_TOKENS(F)};
#undef F

      for (auto &i : sel) {
        if (hash == i.left) {
          m_last.tag = i.right;
        }
      }

      return;
    }

    auto unknown = *m_head;
    m_head++;

    m_last.tag = Token::Error;
    m_last.start = m_last.end = get_position();
    m_last.end++;

    throw UnknownCharacterExn{
        .at = get_position(),
        .what = unknown,
    };
  }

  Token m_last;
  char const *m_text, *m_head;
};

enum FileOpenFlags : std::uint8_t {
  Read = 0x1,
  Write = 0x2,
  Text = 0x4,
  Exclusive = 0x8,
  Override = 0x10,
};

struct CError {
  int err;
};

struct InvalidMode {};

class File {
public:
  File() = delete;
  File(char const *path, std::uint8_t flags) {
    using ::FileOpenFlags;

    char const *mode = "";

    switch (flags) {
    case Read:
      mode = "rb";
      break;
    case Read | Text:
      mode = "r";
      break;
    case Write:
      mode = "wb";
      break;
    case Write | Text:
      mode = "w";
      break;
    case Read | Write:
      mode = "r+b";
      break;
    case Read | Write | Override:
      mode = "w+b";
      break;
    case Read | Write | Override | Text:
      mode = "w+";
      break;
    case Read | Write | Exclusive:
      mode = "w+bx";
      break;
    case Read | Write | Exclusive | Text:
      mode = "w+x";
      break;
    default:
      throw InvalidMode{};
    }

    m_handle = fopen(path, mode);

    if (m_handle == nullptr) {
      throw CError{.err = errno};
    }
  }

  ~File() {
    fclose(m_handle);
  }

  auto read_all() -> Array<char> {
    auto result = Array<char>();

    fseek(m_handle, 0, SEEK_END);
    auto size = ftell(m_handle);
    result.reserve(size);
    rewind(m_handle);

    fread(result.data(), size, 1, m_handle);
    result.push(size, nullptr);

    return result;
  }

private:
  std::FILE *m_handle;
  std::uint8_t m_flags;
};

struct StringSlice {
  std::size_t length;
  std::uint8_t const *data;
};

struct Parser;
void pretty_print(Parser const &p, std::size_t node, unsigned indent);

struct Symbol {
  std::size_t inner;

  void pp(Parser const &p, unsigned indent);
};

class Interner {
public:
  auto add(std::size_t len, std::uint8_t const *data) -> Symbol {
    auto hash = fnv(len, data);

    for (std::size_t i = 0; i < m_hashes.size(); i++) {
      if (m_hashes[i] == hash) {
        return Symbol(i);
      }
    }

    auto offset = m_data.size();
    auto ix = m_hashes.size();

    m_data.push(len, data);
    m_hashes.push(hash);
    m_slices.push(Ref{
        .length = len,
        .offset = offset,
    });

    return Symbol(ix);
  }

  auto slice(Symbol sym) const -> StringSlice {
    auto s = StringSlice{};
    auto r = m_slices[sym.inner];

    s.length = r.length;
    s.data = m_data.data() + r.offset;
    return s;
  }

private:
  struct Ref {
    std::size_t length, offset;
  };

  Array<std::uint8_t> m_data;
  Array<Ref> m_slices;
  Array<std::uint64_t> m_hashes;
};

#define S(n) Symbol n
#define N(n) NodeRef n
#define Z(n) std::size_t n

/* X(name in enum, name in Node::as, number of members, and name of each member)
 */
#define X_AST_NODE(X)                                                          \
  X(ExprIdentifier, exp_identifier, 1, S(i_name))                              \
  X(ExprAdd, exp_add, 2, N(n_left), N(n_right))                                \
  X(Span, span, 2, Z(offset), Z(length))                                       \
  X(WFile, w_file, 1, N(n_span))                                               \
  X(WExpression, w_expression, 1, N(n_inner))                                  \
  X(WParameter, w_parameter, 1, N(n_inner))                                    \
  X(ParamPositional, param_positional, 2, S(i_name), N(n_type))                \
  X(ParameterList, param_list, 1, N(n_span))                                   \
  X(WType, w_type, 1, N(n_inner))                                              \
  X(TyNamed, ty_named, 1, S(i_name))                                           \
  X(WToplevel, w_toplevel, 1, N(n_inner))                                      \
  X(TopFn, top_fn, 4, S(i_name), N(n_parameters), N(n_return), N(n_value))     \
  X(ExprPass, expr_pass, 0)                                                    \
  X(TyPass, ty_pass, 0)                                                        \
  X(ExprInteger, _expr_integer, 0)

struct UnexpectedTokenExn {
  std::size_t position;
  Token::Tag expected, got;
  Token::Tag const *choices;
};

constexpr std::size_t MAX_WORDS = 4;

struct NodeRef {
  std::size_t inner;

  void pp(Parser const &p, unsigned indent);
};

struct SpanRef {
  std::size_t inner;

  void pp(Parser const &p, unsigned indent);
};

struct Parser {
  struct Node {
    enum Tag {
#define XAN_DEFTAG(E, _1, _2, ...) E,
      X_AST_NODE(XAN_DEFTAG)
#undef XAN_DEFTAG
    } tag;

#define XAN_X0()
#define XAN_X1(V) V
#define XAN_X2(L, R) XAN_X1(L; XAN_X1(R))
#define XAN_X3(L, M, R) XAN_X1(L; XAN_X2(M, R))
#define XAN_X4(A, B, C, D) XAN_X1(A; XAN_X3(B, C, D))
#define XAN_DEFUNION(E, M, N, ...)                                             \
  struct {                                                                     \
    XAN_X##N(__VA_ARGS__);                                                     \
  } M;
    union {
      uint64_t integer;
      double floating;

      X_AST_NODE(XAN_DEFUNION)
      std::size_t words[MAX_WORDS];
    } as;
  };

  Parser() = delete;
  Parser(Lexer &lx) : lexer(lx) {
    lexer.next();
  }

  auto add_node(Parser::Node n) -> NodeRef {
    auto ix = nodes.size();
    nodes.push(n);
    return NodeRef(ix);
  }

  auto intern_this() -> Symbol {
    return interner.add(lexer.last().size(),
                        reinterpret_cast<std::uint8_t const *>(
                            lexer.data() + lexer.last().start));
  }

  auto check(Token::Tag tag) const -> bool {
    return lexer.last().tag == tag;
  }

  auto match(Token::Tag tag) -> bool {
    if (check(tag)) {
      lexer.next();
      return true;
    }

    return false;
  }

  void must(Token::Tag tag) const {
    if (not check(tag)) {
      throw UnexpectedTokenExn{
          .position = lexer.get_position(),
          .expected = tag,
          .got = lexer.last().tag,
          .choices = nullptr,
      };
    }
  }

  void must(Token::Tag const *tags) const {
    auto size = 0;

    auto matched = false;

    for (auto i = 0; not matched and tags[i] != Token::Eof; i++) {
      size++;
      matched = lexer.last().tag == tags[i];
    }

    size++;

    auto *choices = new Token::Tag[size];
    std::memcpy(choices, tags, size * sizeof(*tags));

    if (not matched) {
      throw UnexpectedTokenExn{
          .position = lexer.get_position(),
          .got = lexer.last().tag,
          .choices = choices,
      };
    }
  }

  void expect(Token::Tag tag) {
    must(tag);
    lexer.next();
  }

  void expect(Token::Tag const *tag) {
    must(tag);
    lexer.next();
  }

  auto create_span(Array<NodeRef> const &items) -> NodeRef {
    auto offset = span_data.size();
    span_data.push(items.size(), items.data());

    return add_node(Parser::Node{
        .tag = Parser::Node::Span,
        .as{
            .span{
                .offset = offset,
                .length = items.size(),
            },
        },
    });
  }

  Lexer &lexer;
  Array<Node> nodes;
  Array<NodeRef> span_data;
  Interner interner;
};

#define EXPECT(...) expect((Token::Tag const[]){__VA_ARGS__, Token::Eof})

static_assert(sizeof(Parser::Node) == (MAX_WORDS + 1) * sizeof(std::size_t));

constexpr bool ALLOW_TRACE = false;

#define TRACE                                                                  \
  if (ALLOW_TRACE)                                                             \
  std::printf("trace: %s\n", __func__)

namespace parse {
#define RULE(n) auto n(Parser &p)

RULE(identifier)->Symbol {
  TRACE;

  auto sym = p.intern_this();
  p.expect(Token::Identifier);
  return sym;
}

RULE(type_inner)->NodeRef {
  TRACE;

  if (p.check(Token::Identifier)) {
    auto name = identifier(p);
    return p.add_node(Parser::Node{.tag = Parser::Node::TyNamed,
                                   .as{.ty_named{.i_name = name}}});
  }

  p.EXPECT(Token::Identifier);
  return NodeRef(-1);
}

RULE(type)->NodeRef {
  TRACE;

  auto inner = type_inner(p);

  return p.add_node(
      Parser::Node{.tag = Parser::Node::WType, .as{.w_type{.n_inner = inner}}});
}

RULE(parameter)->NodeRef {
  TRACE;

  auto name = identifier(p);
  auto ty = type(p);

  return p.add_node(
      Parser::Node{.tag = Parser::Node::ParamPositional,
                   .as{.param_positional = {.i_name = name, .n_type = ty}}});
}

RULE(parameter_list)->NodeRef {
  TRACE;

  auto params = Array<NodeRef>();
  p.expect(Token::LParen);

  if (not p.check(Token::RParen)) {
    auto param = parameter(p);
    params.push(param);

    while (p.match(Token::Comma)) {
      param = parameter(p);
      params.push(param);
    }
  }

  p.expect(Token::RParen);

  auto span = p.create_span(params);
  return p.add_node(Parser::Node{.tag = Parser::Node::ParameterList,
                                 .as{.param_list{.n_span = span}}});
}

RULE(expr_inner)->NodeRef {
  TRACE;

  if (p.match(Token::Pass)) {
    return p.add_node(Parser::Node{.tag = Parser::Node::ExprPass});
  }

  if (p.check(Token::Int)) {
    auto value = p.lexer.last().extra.integer;
    p.lexer.next();

    return p.add_node(
        Parser::Node{.tag = Parser::Node::ExprInteger, .as{.integer = value}});
  }

  p.EXPECT(Token::Pass, Token::Int);
  return NodeRef(-1);
}

RULE(expr)->NodeRef {
  TRACE;

  auto inner = expr_inner(p);

  return p.add_node(Parser::Node{.tag = Parser::Node::WExpression,
                                 .as{.w_expression{.n_inner = inner}}});
}

auto instantiate_pass(Parser &p) -> NodeRef {
  return p.add_node(Parser::Node{.tag = Parser::Node::TyPass});
}

RULE(fn)->NodeRef {
  TRACE;

  auto name = identifier(p);

  auto params = parameter_list(p);

  auto type = NodeRef(0);

  if (not p.check(Token::Eq)) {
    type = parse::type(p);
  } else {
    type = instantiate_pass(p);
  }

  p.expect(Token::Eq);

  auto value = expr(p);

  p.expect(Token::Semicolon);

  return p.add_node(Parser::Node{.tag = Parser::Node::TopFn,
                                 .as{.top_fn{.i_name = name,
                                             .n_parameters = params,
                                             .n_return = type,
                                             .n_value = value}}});
}

RULE(toplevel)->NodeRef {
  TRACE;

  if (p.match(Token::Fn)) {
    auto ref = fn(p);
    return ref;
  }

  p.EXPECT(Token::Fn);
  return NodeRef(-1);
}

RULE(main)->NodeRef {
  TRACE;

  auto tops = Array<NodeRef>();

  while (not p.check(Token::Eof)) {
    auto node = toplevel(p);
    tops.push(node);
  }

  auto span = p.create_span(tops);
  return p.add_node(
      Parser::Node{.tag = Parser::Node::WFile, .as{.w_file{.n_span = span}}});
}

#undef RULE
} // namespace parse

constexpr auto tag_to_string(Token::Tag tag) -> char const * {
#define X_T2S(E, S)                                                            \
  case Token::E:                                                               \
    return S;
  switch (tag) {
    X_TOKEN(X_T2S);
  default:
    return "???";
  }
#undef X_T2S
}

void do_indent(int n) {
  TRACE;

  while (n-- > 0) {
    std::printf("  ");
  }
}

void Symbol::pp(Parser const &p, unsigned int indent) {
  TRACE;
  do_indent(indent);
  auto slice = p.interner.slice(*this);
  std::printf("slice: \"%.*s\"", static_cast<int>(slice.length), slice.data);
  std::putchar('\n');
}

void NodeRef::pp(Parser const &p, unsigned int indent) {
  TRACE;
  do_indent(indent);
  pretty_print(p, this->inner, indent);
}

void SpanRef::pp(Parser const &p, unsigned int indent) {
  TRACE;
  std::printf("span: %zu", this->inner);
  std::putchar('\n');
}

void pretty_print(Parser const &p, std::size_t node, unsigned indent = 0) {
  TRACE;
  // do_indent(indent);

  auto nd = p.nodes[node];

  auto d = NodeRef(0);
  auto s = Symbol(0);
  auto *m = &nd.as;
  size_t z = 0;

  if (nd.tag == Parser::Node::ExprInteger) {
    std::printf("integer: %lu\n", nd.as.integer);
    return;
  }

  if (nd.tag == Parser::Node::Span) {
    std::printf("Span[%zu]\n", nd.as.span.length);

    for (std::size_t i = 0; i < nd.as.span.length; i++) {
      do_indent(indent + 1);
      pretty_print(p, p.span_data[nd.as.span.offset + i].inner, indent + 1);
    }

    return;
  }
#undef S
#undef Z
#undef N

  // uhh
#define S(n)                                                                   \
  s = Q->n;                                                                    \
  Symbol(s).pp(p, indent + 1)

#define Z(n)                                                                   \
  z = Q->n;                                                                    \
  std::printf("%zu", z)

#define N(n)                                                                   \
  d = Q->n;                                                                    \
  d.pp(p, indent + 1)

#define CW(E, M, ...)                                                          \
  case Parser::Node::E: {                                                      \
    std::printf(#E "\n");                                                      \
    auto *Q = &m->M;                                                           \
    __VA_ARGS__;                                                               \
  } break;

#define XP0(E, M) CW(E, M)
#define XP1(E, M, A) CW(E, M, A)
#define XP2(E, M, A, B) CW(E, M, A; B)
#define XP3(E, M, A, B, C) CW(E, M, A; B; C)
#define XP4(E, M, A, B, C, D) CW(E, M, A; B; C; D)
#define XPP(E, M, N, ...) XP##N(E, M __VA_OPT__(, ) __VA_ARGS__)

  switch (nd.tag) {
    // TODO: make this work
    X_AST_NODE(XPP)
  default:
    break;
  }
}

auto main() -> int {
  auto file = File("thing.tl", FileOpenFlags::Read | FileOpenFlags::Text);
  auto textbuf = file.read_all();
  textbuf.push(0);

  auto const *text = textbuf.data();
  auto lexer = Lexer(text);
  lexer.skip_whitespace = true;
  lexer.reporting = true;

  auto parser = Parser(lexer);

  try {
    auto got = parse::main(parser);
    got.pp(parser, 0);
  } catch (UnexpectedTokenExn const &exn) {
    char const *got = tag_to_string(exn.got);

    if (exn.choices != nullptr) {
      std::printf("at offset %zu, expected one of ", exn.position);
      for (auto i = 0; exn.choices[i] != Token::Eof; i++) {
        char const *exp = tag_to_string(exn.choices[i]);
        std::printf("%s, ", exp);
      }
      std::printf("got %s\n", got);
      delete[] exn.choices;
    } else {
      char const *exp = tag_to_string(exn.expected);
      std::printf("at offset %zu, expected %s, got %s\n", exn.position, exp,
                  got);
    }
  };

  /*
  do {
    try {
      std::printf("got: %d (%.*s)\n", lexer.last().tag,
                  static_cast<int>(lexer.last().size()),
                  text + lexer.last().start);
      lexer.next();
    } catch (UnknownCharacterExn exn) {
      std::printf("unknown character at %zu: %02x (`%c`)\n", exn.at, exn.what,
                  exn.what);
    }
  } while (lexer.last().tag != Token::Eof);*/

  return 0;
}
