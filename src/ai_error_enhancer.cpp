#include "first/ai_error_enhancer.h"
#include <cstdlib>
#include <sstream>
#include <algorithm>
#include <cctype>

#ifdef FIRST_HAS_CURL
#include <curl/curl.h>
#endif

namespace first {

// ---------------------------------------------------------------------------
// Internal helpers
// ---------------------------------------------------------------------------
namespace {

static std::string jsonEscape(const std::string& s) {
    std::string out;
    out.reserve(s.size() + 16);
    for (unsigned char c : s) {
        switch (c) {
        case '"':  out += "\\\""; break;
        case '\\': out += "\\\\"; break;
        case '\n': out += "\\n";  break;
        case '\r': out += "\\r";  break;
        case '\t': out += "\\t";  break;
        default:
            if (c < 0x20) {
                char buf[8];
                snprintf(buf, sizeof(buf), "\\u%04x", (unsigned)c);
                out += buf;
            } else {
                out += (char)c;
            }
        }
    }
    return out;
}

// Naive JSON string field extractor — sufficient for well-formed API responses.
// Finds the first "key": "value" in `json` starting at `searchFrom` and returns
// the unescaped value.
static std::string extractJsonStringField(const std::string& json,
                                           const std::string& key,
                                           size_t searchFrom = 0) {
    std::string needle = "\"" + key + "\"";
    auto pos = json.find(needle, searchFrom);
    if (pos == std::string::npos) return {};
    pos += needle.size();
    while (pos < json.size() && (json[pos] == ' ' || json[pos] == '\t' || json[pos] == ':'))
        ++pos;
    if (pos >= json.size() || json[pos] != '"') return {};
    ++pos;
    std::string value;
    while (pos < json.size() && json[pos] != '"') {
        if (json[pos] == '\\' && pos + 1 < json.size()) {
            char esc = json[pos + 1];
            switch (esc) {
            case '"':  value += '"';  break;
            case '\\': value += '\\'; break;
            case 'n':  value += '\n'; break;
            case 'r':  value += '\r'; break;
            case 't':  value += '\t'; break;
            default:   value += esc;  break;
            }
            pos += 2;
        } else {
            value += json[pos++];
        }
    }
    return value;
}

#ifdef FIRST_HAS_CURL
static size_t curlWriteCallback(void* contents, size_t size, size_t nmemb, std::string* out) {
    out->append(static_cast<char*>(contents), size * nmemb);
    return size * nmemb;
}
#endif

} // namespace

// ---------------------------------------------------------------------------
// Provider config table
// ---------------------------------------------------------------------------
AIErrorEnhancer::ProviderConfig AIErrorEnhancer::configFor(Provider p) {
    switch (p) {
    case Provider::Anthropic:
        return {"https://api.anthropic.com/v1/messages",
                "claude-haiku-4-5-20251001",
                "anthropic"};
    case Provider::OpenAI:
        return {"https://api.openai.com/v1/chat/completions",
                "gpt-4o-mini",
                "openai"};
    case Provider::DeepSeek:
        return {"https://api.deepseek.com/v1/chat/completions",
                "deepseek-chat",
                "openai"};
    case Provider::Kimi:
        return {"https://api.moonshot.cn/v1/chat/completions",
                "moonshot-v1-8k",
                "openai"};
    default:
        return {};
    }
}

// ---------------------------------------------------------------------------
// Constructor: auto-detect provider from env vars (priority order)
// ---------------------------------------------------------------------------
AIErrorEnhancer::AIErrorEnhancer() : provider_(Provider::None), available_(false) {
    struct Candidate { const char* envVar; Provider p; };
    static const Candidate candidates[] = {
        {"ANTHROPIC_API_KEY", Provider::Anthropic},
        {"OPENAI_API_KEY",    Provider::OpenAI},
        {"DEEPSEEK_API_KEY",  Provider::DeepSeek},
        {"MOONSHOT_API_KEY",  Provider::Kimi},
    };
    for (const auto& c : candidates) {
        const char* val = std::getenv(c.envVar);
        if (val && val[0] != '\0') {
            provider_ = c.p;
            apiKey_   = val;
            break;
        }
    }
#ifdef FIRST_HAS_CURL
    available_ = (provider_ != Provider::None);
#endif
}

bool AIErrorEnhancer::setProvider(const std::string& name) {
    // Convert to lowercase for comparison
    std::string lower = name;
    for (char& c : lower) c = (char)std::tolower((unsigned char)c);

    Provider p;
    if      (lower == "anthropic") p = Provider::Anthropic;
    else if (lower == "openai")    p = Provider::OpenAI;
    else if (lower == "deepseek")  p = Provider::DeepSeek;
    else if (lower == "kimi" || lower == "moonshot") p = Provider::Kimi;
    else if (lower == "none" || lower == "off") {
        provider_  = Provider::None;
        available_ = false;
        return true;
    } else {
        return false; // unknown
    }

    // Find the key for the requested provider
    struct { Provider p; const char* envVar; } keyMap[] = {
        {Provider::Anthropic, "ANTHROPIC_API_KEY"},
        {Provider::OpenAI,    "OPENAI_API_KEY"},
        {Provider::DeepSeek,  "DEEPSEEK_API_KEY"},
        {Provider::Kimi,      "MOONSHOT_API_KEY"},
    };
    for (const auto& e : keyMap) {
        if (e.p == p) {
            const char* val = std::getenv(e.envVar);
            if (val && val[0] != '\0') {
                provider_ = p;
                apiKey_   = val;
#ifdef FIRST_HAS_CURL
                available_ = true;
#endif
                return true;
            }
            // Key not found for the explicitly requested provider
            provider_  = Provider::None;
            available_ = false;
            apiKey_.clear();
            return true; // flag was recognised; caller checks isAvailable()
        }
    }
    return false;
}

std::string AIErrorEnhancer::providerName() const {
    switch (provider_) {
    case Provider::Anthropic: return "anthropic";
    case Provider::OpenAI:    return "openai";
    case Provider::DeepSeek:  return "deepseek";
    case Provider::Kimi:      return "kimi";
    default:                  return "none";
    }
}

// ---------------------------------------------------------------------------
// HTTP POST
// ---------------------------------------------------------------------------
std::string AIErrorEnhancer::httpPost(const std::string& url,
                                       const std::string& jsonBody,
                                       const std::vector<std::string>& headers) {
#ifdef FIRST_HAS_CURL
    CURL* curl = curl_easy_init();
    if (!curl) return {};
    std::string response;
    struct curl_slist* hlist = nullptr;
    for (const auto& h : headers)
        hlist = curl_slist_append(hlist, h.c_str());
    curl_easy_setopt(curl, CURLOPT_URL, url.c_str());
    curl_easy_setopt(curl, CURLOPT_POST, 1L);
    curl_easy_setopt(curl, CURLOPT_POSTFIELDS, jsonBody.c_str());
    curl_easy_setopt(curl, CURLOPT_POSTFIELDSIZE, (long)jsonBody.size());
    curl_easy_setopt(curl, CURLOPT_HTTPHEADER, hlist);
    curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, curlWriteCallback);
    curl_easy_setopt(curl, CURLOPT_WRITEDATA, &response);
    curl_easy_setopt(curl, CURLOPT_TIMEOUT, 20L);
    curl_easy_setopt(curl, CURLOPT_SSL_VERIFYPEER, 1L);
    CURLcode rc = curl_easy_perform(curl);
    curl_slist_free_all(hlist);
    curl_easy_cleanup(curl);
    if (rc != CURLE_OK) return {};
    return response;
#else
    (void)url; (void)jsonBody; (void)headers;
    return {};
#endif
}

// ---------------------------------------------------------------------------
// Request body builders
// ---------------------------------------------------------------------------
std::string AIErrorEnhancer::buildAnthropicBody(const std::string& model,
                                                  const std::string& systemPrompt,
                                                  const std::string& userPrompt) {
    return "{\"model\":\"" + jsonEscape(model) + "\","
           "\"max_tokens\":512,"
           "\"system\":\"" + jsonEscape(systemPrompt) + "\","
           "\"messages\":[{\"role\":\"user\",\"content\":\"" + jsonEscape(userPrompt) + "\"}]}";
}

std::string AIErrorEnhancer::buildOpenAIBody(const std::string& model,
                                              const std::string& systemPrompt,
                                              const std::string& userPrompt) {
    return "{\"model\":\"" + jsonEscape(model) + "\","
           "\"max_tokens\":512,"
           "\"messages\":["
             "{\"role\":\"system\",\"content\":\"" + jsonEscape(systemPrompt) + "\"},"
             "{\"role\":\"user\",\"content\":\"" + jsonEscape(userPrompt) + "\"}"
           "]}";
}

// ---------------------------------------------------------------------------
// Response text extractors
// ---------------------------------------------------------------------------
std::string AIErrorEnhancer::extractAnthropicText(const std::string& json) {
    // {"content":[{"type":"text","text":"..."}], ...}
    auto pos = json.find("\"content\"");
    if (pos == std::string::npos) return {};
    return extractJsonStringField(json, "text", pos);
}

std::string AIErrorEnhancer::extractOpenAIText(const std::string& json) {
    // {"choices":[{"message":{"role":"assistant","content":"..."}}], ...}
    auto choicesPos = json.find("\"choices\"");
    if (choicesPos == std::string::npos) return {};
    auto msgPos = json.find("\"message\"", choicesPos);
    if (msgPos == std::string::npos) return {};
    return extractJsonStringField(json, "content", msgPos);
}

// ---------------------------------------------------------------------------
// Prompt builder
// ---------------------------------------------------------------------------
std::string AIErrorEnhancer::buildPrompt(const std::vector<CompilerError>& errors) {
    std::ostringstream ss;
    ss << "Here are compiler errors from a First language source file (a functional language "
          "with dependent types like Vec<T,n>, Fin<n>, Sigma types, and type-level functions).\n\n"
          "For each numbered error below, write exactly one sentence (max 20 words) explaining "
          "what went wrong and how to fix it. "
          "Reply with ONLY the numbered explanations, one per line:\n"
          "1. <explanation>\n2. <explanation>\n\nErrors:\n";
    size_t n = 0;
    for (const auto& err : errors) {
        if (err.level != ErrorLevel::Error) continue;
        ++n;
        ss << n << ". [" << err.location.getFile() << ":"
           << err.location.getLine() << ":" << err.location.getColumn()
           << "] " << err.message;
        if (!err.sourceLine.empty())
            ss << "\n   Source: " << err.sourceLine;
        ss << "\n";
    }
    return ss.str();
}

// ---------------------------------------------------------------------------
// Response parser
// ---------------------------------------------------------------------------
std::vector<std::string> AIErrorEnhancer::parseExplanations(const std::string& text,
                                                              size_t expectedCount) {
    std::vector<std::string> results(expectedCount);
    std::istringstream stream(text);
    std::string line;
    while (std::getline(stream, line)) {
        size_t start = line.find_first_not_of(" \t");
        if (start == std::string::npos) continue;
        line = line.substr(start);
        size_t dot = line.find('.');
        if (dot == std::string::npos || dot == 0 || dot > 3) continue;
        bool allDigits = true;
        for (size_t i = 0; i < dot; ++i)
            if (!std::isdigit((unsigned char)line[i])) { allDigits = false; break; }
        if (!allDigits) continue;
        size_t idx = static_cast<size_t>(std::stoul(line.substr(0, dot)));
        if (idx == 0 || idx > expectedCount) continue;
        size_t textStart = dot + 1;
        while (textStart < line.size() && line[textStart] == ' ') ++textStart;
        results[idx - 1] = line.substr(textStart);
    }
    return results;
}

// ---------------------------------------------------------------------------
// Main entry point
// ---------------------------------------------------------------------------
void AIErrorEnhancer::enhance(ErrorReporter& reporter) {
    if (!available_) return;

    const auto& errors = reporter.getErrors();
    std::vector<size_t> errorIndices;
    for (size_t i = 0; i < errors.size(); ++i)
        if (errors[i].level == ErrorLevel::Error)
            errorIndices.push_back(i);
    if (errorIndices.empty()) return;

    std::string prompt = buildPrompt(errors);

    static const char* systemPrompt =
        "You are a concise compiler assistant for the First programming language. "
        "Explain each error in one plain-language sentence telling the developer "
        "what went wrong and what to change. Never expose internal type encodings "
        "like $nat_var: or $nat: prefixes — translate them to readable names.";

    ProviderConfig cfg = configFor(provider_);
    std::string model = modelOverride_.empty() ? cfg.defaultModel : modelOverride_;

    std::string body;
    std::vector<std::string> hdrs = {"Content-Type: application/json"};

    if (cfg.format == "anthropic") {
        body = buildAnthropicBody(model, systemPrompt, prompt);
        hdrs.push_back("x-api-key: " + apiKey_);
        hdrs.push_back("anthropic-version: 2023-06-01");
    } else {
        // OpenAI-compatible (OpenAI, DeepSeek, Kimi)
        body = buildOpenAIBody(model, systemPrompt, prompt);
        hdrs.push_back("Authorization: Bearer " + apiKey_);
    }

    std::string response = httpPost(cfg.endpoint, body, hdrs);
    if (response.empty()) return;

    std::string text = (cfg.format == "anthropic")
        ? extractAnthropicText(response)
        : extractOpenAIText(response);
    if (text.empty()) return;

    auto explanations = parseExplanations(text, errorIndices.size());
    for (size_t i = 0; i < errorIndices.size() && i < explanations.size(); ++i) {
        if (!explanations[i].empty())
            reporter.addHelpToError(errorIndices[i],
                "[" + providerName() + "] " + explanations[i]);
    }
}

} // namespace first
