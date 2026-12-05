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
    resize_to(m_size + 1);
    m_data[m_size] = x;
    m_size++;
  }

  void push(std::size_t n, T *v) {
    resize_to(m_size + n);
    memcpy(m_data + m_size, v, n * sizeof(T));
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

private:
  void resize_to(std::size_t tgt) {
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
    std::memcpy(newdata, m_data, m_capacity * sizeof(T));
    delete[] m_data;
    m_data = newdata;
    m_capacity = newcap;
  }

  std::size_t m_size = 0, m_capacity = 0;
  T *m_data = nullptr;
};

using ByteArray = Array<std::uint8_t>;

struct Token {
  Token() : tag(Eof), start(0), end(0) {
  }

  enum Tag {
    Eof,        // <eof>
    Whitespace, // <ws>
    Error,      // <err>
    Identifier, // <id>
    Comment,    // <comment>
    String,     // <str>
    Char,       // <chr>
    Int,        // <int>
    Float,      // <float>
    Plus,       // +
    Dash,       // -
    Star,       // *
    Slash,      // /
    Lt,         // <
    Gt,         // >
    Leq,        // <=
    Geq,        // >
    Neq,        // !=
    Eq,         // =
    Shl,        // <<
    Shr,        // >>
    And,        // &
    Or,         // |
    Xor,        // ^
    Not,        // !
    LParen,     // (
    RParen,     // )
    LBrac,      // [
    RBrac,      // ]
    LCurl,      // {
    RCurl,      // }
    Dot,        // .
    Comma,      // ,
    Colon,      // :
    Semicolon,  // ;
    Module,     // module
    Sig,        // sig
    Import,     // import
    Type,       // type
    Let,        // let
    Mut,        // mut
    Const,      // const
    Match,      // match
    Using,      // using
    Set,        // set
    Label,      // label
    Break,      // break
    As,         // as
    Pass,       // pass
    Fn,         // fn
    Extends,    // extends
    Self,       // self
    Defer,      // defer
    While,      // while
    In,         // in
    Sub,        // sub
  } tag;

  union {
    uint64_t integer;
    double floating;
  } extra;

  std::size_t start, end;

  auto size() const -> std::size_t {
    return end - start;
  }
};

struct UnknownCharacterExn {
  std::size_t at;
  char what;
};

class Lexer {
public:
  Lexer() = delete;
  Lexer(char const *text) : m_text(text), m_head(text) {
  }

  auto next() -> Token::Tag {
    step();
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

private:
  void step() {
    if (*m_head == 0) {
      m_last.tag = Token::Eof;
      m_last.start = m_last.end = get_position();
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

auto main() -> int {
  auto const *text = "let pi = 3;";
  auto lexer = Lexer(text);

  do {
    try {
      lexer.next();
      std::printf("got: %d (%.*s)\n", lexer.last().tag,
                  static_cast<int>(lexer.last().size()),
                  text + lexer.last().start);
    } catch (UnknownCharacterExn exn) {
      std::printf("unknown character at %zu: %02x (`%c`)\n", exn.at, exn.what,
                  exn.what);
    }
  } while (lexer.last().tag != Token::Eof);

  return 0;
}
