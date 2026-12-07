// glsl-to-json: print glslang's typed AST of a GLSL compute shader as JSON.
//
// The output keeps glslang's own vocabulary (operator names such as EOpAdd,
// storage qualifiers, built-in variable names) and does no lowering; faial
// reads it in inference/lib/g_lang.ml. Vulkan GLSL rules apply.
//
//   glsl-to-json [-DNAME[=VALUE]]... [-IDIR]... FILE

#include <cmath>
#include <cstdio>
#include <fstream>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

#include "glslang/Include/intermediate.h"
#include "glslang/MachineIndependent/localintermediate.h"
#include "glslang/Public/ResourceLimits.h"
#include "glslang/Public/ShaderLang.h"

#include "op_names.inc"

namespace {

class Json {
 public:
  explicit Json(std::ostream& out) : out_(out) {}
  void begin_object() { separate(); out_ << '{'; first_ = true; }
  void end_object() { out_ << '}'; first_ = false; }
  void begin_array() { separate(); out_ << '['; first_ = true; }
  void end_array() { out_ << ']'; first_ = false; }
  void key(const char* k) { separate(); string_body(k); out_ << ':'; first_ = true; }
  void string(const std::string& s) { separate(); string_body(s); }
  void number(long long v) { separate(); out_ << v; }
  void unsigned_number(unsigned long long v) { separate(); out_ << v; }
  void real(double v) {
    separate();
    if (!std::isfinite(v)) {  // JSON has no NaN or infinity
      out_ << "null";
      return;
    }
    std::ostringstream s;
    s.precision(17);
    s << v;
    std::string text = s.str();
    // Keep a decimal point so that readers see a float, not an integer.
    if (text.find_first_of(".e") == std::string::npos) text += ".0";
    out_ << text;
  }
  void boolean(bool b) { separate(); out_ << (b ? "true" : "false"); }
  void null() { separate(); out_ << "null"; }
  void field(const char* k, const std::string& v) { key(k); string(v); }
  void field(const char* k, const char* v) { key(k); string(v); }
  void field(const char* k, long long v) { key(k); number(v); }
  void field(const char* k, int v) { key(k); number(v); }
  void field(const char* k, unsigned int v) { key(k); unsigned_number(v); }
  void field(const char* k, bool v) { key(k); boolean(v); }

 private:
  void separate() {
    if (!first_) out_ << ',';
    first_ = false;
  }
  void string_body(const std::string& s) {
    out_ << '"';
    for (unsigned char c : s) {
      switch (c) {
        case '"': out_ << "\\\""; break;
        case '\\': out_ << "\\\\"; break;
        case '\n': out_ << "\\n"; break;
        case '\r': out_ << "\\r"; break;
        case '\t': out_ << "\\t"; break;
        default:
          if (c < 0x20) {
            char buf[8];
            std::snprintf(buf, sizeof buf, "\\u%04x", c);
            out_ << buf;
          } else {
            out_ << c;
          }
      }
    }
    out_ << '"';
  }
  std::ostream& out_;
  bool first_ = true;
};

const char* sampler_dim(glslang::TSamplerDim d) {
  switch (d) {
    case glslang::Esd1D: return "1D";
    case glslang::Esd2D: return "2D";
    case glslang::Esd3D: return "3D";
    case glslang::EsdCube: return "Cube";
    case glslang::EsdRect: return "Rect";
    case glslang::EsdBuffer: return "Buffer";
    case glslang::EsdSubpass: return "Subpass";
    default: return "other";
  }
}

class Exporter {
 public:
  explicit Exporter(Json& j) : j_(j) {}

  void loc(const glslang::TSourceLoc& l) {
    j_.key("loc");
    j_.begin_object();
    j_.field("file", l.getFilenameStr());
    j_.field("line", l.line);
    j_.field("col", l.column);
    j_.end_object();
  }

  void qualifier(const glslang::TQualifier& q) {
    j_.key("qualifier");
    j_.begin_object();
    j_.field("storage", glslang::GetStorageQualifierString(q.storage));
    if (q.builtIn != glslang::EbvNone)
      j_.field("builtin", glslang::GetBuiltInVariableString(q.builtIn));
    if (q.hasSet()) j_.field("set", q.layoutSet);
    if (q.hasBinding()) j_.field("binding", q.layoutBinding);
    if (q.layoutPushConstant) j_.field("push_constant", true);
    if (q.readonly) j_.field("readonly", true);
    if (q.writeonly) j_.field("writeonly", true);
    if (q.coherent) j_.field("coherent", true);
    if (q.volatil) j_.field("volatile", true);
    if (q.isSpecConstant()) j_.field("spec_constant", true);
    if (q.hasSpecConstantId()) j_.field("spec_id", q.layoutSpecConstantId);
    if (q.layoutFormat != glslang::ElfNone)
      j_.field("format", glslang::TQualifier::getLayoutFormatString(q.layoutFormat));
    j_.end_object();
  }

  void type(const glslang::TType& t, const char* k = "type") {
    j_.key(k);
    j_.begin_object();
    j_.field("basic", glslang::TType::getBasicString(t.getBasicType()));
    if (t.getVectorSize() > 1) j_.field("vector", t.getVectorSize());
    if (t.isMatrix()) {
      j_.key("matrix");
      j_.begin_array();
      j_.number(t.getMatrixCols());
      j_.number(t.getMatrixRows());
      j_.end_array();
    }
    if (t.isArray()) {
      // Outermost dimension first; 0 stands for an unsized dimension.
      const glslang::TArraySizes* sizes = t.getArraySizes();
      j_.key("array");
      j_.begin_array();
      for (int i = 0; i < sizes->getNumDims(); ++i) j_.unsigned_number(sizes->getDimSize(i));
      j_.end_array();
    }
    if (t.isStruct()) {
      j_.field("type_name", t.getTypeName().c_str());
      j_.key("fields");
      j_.begin_array();
      for (const glslang::TTypeLoc& f : *t.getStruct()) {
        j_.begin_object();
        j_.field("name", f.type->getFieldName().c_str());
        type(*f.type);
        j_.end_object();
      }
      j_.end_array();
    }
    if (t.isCoopMat()) {
      // KHR parameters: scope, rows, columns, use. A size given by a
      // specialization constant is printed as absent.
      j_.key("coopmat");
      j_.begin_object();
      const glslang::TTypeParameters* p = t.getTypeParameters();
      if (t.isCoopMatKHR() && p != nullptr && p->arraySizes != nullptr &&
          p->arraySizes->getNumDims() == 4) {
        for (int i : {1, 2}) {
          if (p->arraySizes->getDimNode(i) == nullptr)
            j_.field(i == 1 ? "rows" : "columns", p->arraySizes->getDimSize(i));
        }
      }
      j_.end_object();
    }
    if (t.getBasicType() == glslang::EbtSampler) {
      const glslang::TSampler& s = t.getSampler();
      j_.key("sampler");
      j_.begin_object();
      j_.field("dim", sampler_dim(s.dim));
      j_.field("arrayed", static_cast<bool>(s.arrayed));
      j_.field("image", s.isImage());
      j_.field("texture", s.isTexture());
      j_.field("combined", s.isCombined());
      j_.field("element", glslang::TType::getBasicString(s.type));
      j_.end_object();
    }
    qualifier(t.getQualifier());
    j_.end_object();
  }

  void constants(const glslang::TConstUnionArray& values) {
    j_.key("values");
    j_.begin_array();
    for (int i = 0; i < values.size(); ++i) {
      const glslang::TConstUnion& v = values[i];
      switch (v.getType()) {
        case glslang::EbtBool: j_.boolean(v.getBConst()); break;
        case glslang::EbtInt: j_.number(v.getIConst()); break;
        case glslang::EbtUint: j_.unsigned_number(v.getUConst()); break;
        case glslang::EbtInt8: j_.number(v.getI8Const()); break;
        case glslang::EbtUint8: j_.unsigned_number(v.getU8Const()); break;
        case glslang::EbtInt16: j_.number(v.getI16Const()); break;
        case glslang::EbtUint16: j_.unsigned_number(v.getU16Const()); break;
        case glslang::EbtInt64: j_.number(v.getI64Const()); break;
        case glslang::EbtUint64: j_.unsigned_number(v.getU64Const()); break;
        case glslang::EbtFloat:
        case glslang::EbtDouble:
        case glslang::EbtFloat16: j_.real(v.getDConst()); break;
        default: j_.null();
      }
    }
    j_.end_array();
  }

  void node(TIntermNode* n) {
    if (n == nullptr) {
      j_.null();
      return;
    }
    j_.begin_object();
    if (auto* s = n->getAsSymbolNode()) {
      j_.field("node", "symbol");
      j_.field("name", s->getName().c_str());
      j_.field("id", static_cast<long long>(s->getId()));
      type(s->getType());
      if (!s->getConstArray().empty()) constants(s->getConstArray());
      // A specialization-constant expression (const int d = cfg >> 20)
      // keeps its value as a subtree.
      if (s->getConstSubtree() != nullptr) {
        j_.key("spec_value");
        node(s->getConstSubtree());
      }
    } else if (auto* c = n->getAsConstantUnion()) {
      j_.field("node", "constant");
      type(c->getType());
      constants(c->getConstArray());
    } else if (auto* b = n->getAsBinaryNode()) {
      j_.field("node", "binary");
      j_.field("op", op_name(b->getOp()));
      type(b->getType());
      j_.key("left");
      node(b->getLeft());
      j_.key("right");
      node(b->getRight());
    } else if (auto* u = n->getAsUnaryNode()) {
      j_.field("node", "unary");
      j_.field("op", op_name(u->getOp()));
      type(u->getType());
      j_.key("operand");
      node(u->getOperand());
    } else if (auto* a = n->getAsAggregate()) {
      j_.field("node", "aggregate");
      j_.field("op", op_name(a->getOp()));
      type(a->getType());
      if (a->getOp() == glslang::EOpFunction || a->getOp() == glslang::EOpFunctionCall) {
        j_.field("name", a->getName().c_str());
        j_.field("user_defined", a->isUserDefined());
      }
      j_.key("args");
      j_.begin_array();
      for (TIntermNode* child : a->getSequence()) node(child);
      j_.end_array();
    } else if (auto* sel = n->getAsSelectionNode()) {
      j_.field("node", "selection");
      type(sel->getType());
      j_.key("cond");
      node(sel->getCondition());
      j_.key("then");
      node(sel->getTrueBlock());
      j_.key("else");
      node(sel->getFalseBlock());
    } else if (auto* l = n->getAsLoopNode()) {
      j_.field("node", "loop");
      j_.field("test_first", l->testFirst());
      j_.key("cond");
      node(l->getTest());
      j_.key("body");
      node(l->getBody());
      j_.key("incr");
      node(l->getTerminal());
    } else if (auto* br = n->getAsBranchNode()) {
      j_.field("node", "branch");
      j_.field("op", op_name(br->getFlowOp()));
      j_.key("expr");
      node(br->getExpression());
    } else if (auto* sw = n->getAsSwitchNode()) {
      j_.field("node", "switch");
      j_.key("cond");
      node(sw->getCondition());
      j_.key("body");
      node(sw->getBody());
    } else {
      j_.field("node", "unknown");
    }
    loc(n->getLoc());
    j_.end_object();
  }

  void translation_unit(const glslang::TIntermediate& im) {
    j_.begin_object();
    j_.field("kind", "GlslTranslationUnit");
    j_.field("version", im.getVersion());
    j_.key("local_size");
    j_.begin_array();
    for (int i = 0; i < 3; ++i) j_.unsigned_number(im.getLocalSize(i));
    j_.end_array();
    j_.key("local_size_spec_id");
    j_.begin_array();
    for (int i = 0; i < 3; ++i) {
      int id = im.getLocalSizeSpecId(i);
      if (id == glslang::TQualifier::layoutNotSet) j_.null(); else j_.number(id);
    }
    j_.end_array();
    j_.key("root");
    node(im.getTreeRoot());
    j_.end_object();
  }

 private:
  Json& j_;
};

class Includer : public glslang::TShader::Includer {
 public:
  explicit Includer(std::vector<std::string> dirs) : dirs_(std::move(dirs)) {}

  IncludeResult* includeLocal(const char* header, const char* includer, size_t) override {
    std::string base = includer ? includer : "";
    auto slash = base.find_last_of('/');
    std::vector<std::string> search;
    search.push_back(slash == std::string::npos ? "." : base.substr(0, slash));
    search.insert(search.end(), dirs_.begin(), dirs_.end());
    return find(header, search);
  }

  IncludeResult* includeSystem(const char* header, const char*, size_t) override {
    return find(header, dirs_);
  }

  void releaseInclude(IncludeResult* result) override {
    if (result) {
      delete static_cast<std::string*>(result->userData);
      delete result;
    }
  }

 private:
  IncludeResult* find(const char* header, const std::vector<std::string>& search) {
    for (const std::string& dir : search) {
      std::string path = dir + "/" + header;
      std::ifstream in(path, std::ios::binary);
      if (!in) continue;
      auto* text = new std::string((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
      return new IncludeResult(path, text->data(), text->size(), text);
    }
    return nullptr;
  }
  std::vector<std::string> dirs_;
};

int usage() {
  std::cerr << "usage: glsl-to-json [-DNAME[=VALUE]]... [-IDIR]... FILE\n";
  return 2;
}

}  // namespace

int main(int argc, char** argv) {
  // #include works as in glslc, which enables this extension by default.
  std::string file, preamble = "#extension GL_GOOGLE_include_directive : enable\n";
  std::vector<std::string> includes;
  for (int i = 1; i < argc; ++i) {
    std::string a = argv[i];
    if (a == "--version") {
      std::cout << "glsl-to-json (glslang " << glslang::GetGlslVersionString() << ")\n";
      return 0;
    } else if (a.rfind("-D", 0) == 0 && a.size() > 2) {
      std::string def = a.substr(2);
      auto eq = def.find('=');
      if (eq == std::string::npos) preamble += "#define " + def + "\n";
      else preamble += "#define " + def.substr(0, eq) + " " + def.substr(eq + 1) + "\n";
    } else if (a.rfind("-I", 0) == 0 && a.size() > 2) {
      includes.push_back(a.substr(2));
    } else if (!a.empty() && a[0] != '-' && file.empty()) {
      file = a;
    } else {
      return usage();
    }
  }
  if (file.empty()) return usage();
  std::ifstream in(file, std::ios::binary);
  if (!in) {
    std::cerr << "glsl-to-json: cannot read " << file << "\n";
    return 1;
  }
  std::string source((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());

  glslang::InitializeProcess();
  int status = 0;
  {
    glslang::TShader shader(EShLangCompute);
    const char* text = source.c_str();
    const char* name = file.c_str();
    shader.setStringsWithLengthsAndNames(&text, nullptr, &name, 1);
    shader.setPreamble(preamble.c_str());
    shader.setEnvInput(glslang::EShSourceGlsl, EShLangCompute, glslang::EShClientVulkan, 100);
    shader.setEnvClient(glslang::EShClientVulkan, glslang::EShTargetVulkan_1_3);
    shader.setEnvTarget(glslang::EShTargetSpv, glslang::EShTargetSpv_1_6);
    Includer includer(includes);
    auto messages = static_cast<EShMessages>(EShMsgSpvRules | EShMsgVulkanRules);
    if (!shader.parse(GetDefaultResources(), 450, ENoProfile, false, false, messages, includer)) {
      std::cerr << shader.getInfoLog() << shader.getInfoDebugLog();
      status = 1;
    } else {
      Json j(std::cout);
      Exporter(j).translation_unit(*shader.getIntermediate());
      std::cout << "\n";
    }
  }
  glslang::FinalizeProcess();
  return status;
}
