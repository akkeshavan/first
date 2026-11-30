#include "first/ai_error_enhancer.h"
#include <cstdlib>
#include <sstream>
#include <algorithm>

#ifdef FIRST_HAS_CURL
#include <curl/curl.h>
#endif

namespace first {

namespace {

// JSON string escaping (no external dependency)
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
                out += c;
            }
        }
    }
    return out;
}

// Extract the value of a JSON string field (naive but sufficient for well-formed API responses).
// Finds the first occurrence of "key": "value" and returns value (unescaped \n, \\, \").
static std::string extractJsonStringField(const std::string& json, const std::string& key) {
    std::string needle = "\"" + key + "\"";
    auto pos = json.find(needle);
    if (pos == std::string::npos) return {};
    pos += needle.size();
    // skip whitespace and colon
    while (pos < json.size() && (json[pos] == ' ' || json[pos] == '\t' || json[pos] == ':')) ++pos;
    if (pos >= json.size() || json[pos] != '"') return {};
    ++pos; // skip opening quote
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

AIErrorEnhancer::AIErrorEnhancer() : available_(false) {
    const char* key = std::getenv("ANTHROPIC_API_KEY");
    if (key && key[0] != '\0') {
        apiKey_ = key;
#ifdef FIRST_HAS_CURL
        available_ = true;
#endif
    }
}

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

std::string AIErrorEnhancer::buildPrompt(const std::vector<CompilerError>& errors) {
    std::ostringstream ss;
    ss << "Here are compiler errors from a First language source file (a functional language "
          "with dependent types like Vec<T,n>, Fin<n>, Sigma types, and type-level functions).\n\n"
          "For each numbered error below, write exactly one sentence (max 20 words) that explains "
          "what went wrong in plain language and suggests the fix. "
          "Reply with ONLY the numbered explanations, one per line, e.g.:\n"
          "1. <explanation>\n2. <explanation>\n\nErrors:\n";
    size_t n = 0;
    for (const auto& err : errors) {
        if (err.level != ErrorLevel::Error) continue;
        ++n;
        ss << n << ". [" << err.location.getFile() << ":"
           << err.location.getLine() << ":" << err.location.getColumn()
           << "] " << jsonEscape(err.message);
        if (!err.sourceLine.empty())
            ss << "\n   Source: " << err.sourceLine;
        ss << "\n";
    }
    return ss.str();
}

std::string AIErrorEnhancer::extractText(const std::string& responseJson) {
    // Anthropic response: {"content":[{"type":"text","text":"..."}], ...}
    // Find first "text" field after "content"
    auto contentPos = responseJson.find("\"content\"");
    if (contentPos == std::string::npos) return {};
    std::string sub = responseJson.substr(contentPos);
    return extractJsonStringField(sub, "text");
}

std::vector<std::string> AIErrorEnhancer::parseExplanations(const std::string& text,
                                                              size_t expectedCount) {
    std::vector<std::string> results(expectedCount);
    std::istringstream stream(text);
    std::string line;
    while (std::getline(stream, line)) {
        // Strip leading whitespace
        size_t start = line.find_first_not_of(" \t");
        if (start == std::string::npos) continue;
        line = line.substr(start);
        // Look for "N. ..." pattern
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

void AIErrorEnhancer::enhance(ErrorReporter& reporter) {
    if (!available_) return;
    const auto& errors = reporter.getErrors();
    // Collect only real errors (not warnings/info) for the API call
    size_t errorCount = 0;
    std::vector<size_t> errorIndices;
    for (size_t i = 0; i < errors.size(); ++i) {
        if (errors[i].level == ErrorLevel::Error) {
            errorIndices.push_back(i);
            ++errorCount;
        }
    }
    if (errorCount == 0) return;

    std::string prompt = buildPrompt(errors);

    // Build Anthropic Messages API request JSON
    std::string systemPrompt =
        "You are a concise compiler assistant for the First programming language. "
        "Explain each error in one plain-language sentence that tells a developer "
        "what went wrong and what to change. Never mention internal type encoding "
        "like $nat_var or $nat: prefixes — translate those to readable names.";

    std::string body =
        "{\"model\":\"claude-haiku-4-5-20251001\","
        "\"max_tokens\":512,"
        "\"system\":\"" + jsonEscape(systemPrompt) + "\","
        "\"messages\":[{\"role\":\"user\",\"content\":\"" + jsonEscape(prompt) + "\"}]}";

    std::vector<std::string> hdrs = {
        "Content-Type: application/json",
        "x-api-key: " + apiKey_,
        "anthropic-version: 2023-06-01"
    };

    std::string response = httpPost("https://api.anthropic.com/v1/messages", body, hdrs);
    if (response.empty()) return;

    std::string text = extractText(response);
    if (text.empty()) return;

    auto explanations = parseExplanations(text, errorCount);
    for (size_t i = 0; i < errorIndices.size() && i < explanations.size(); ++i) {
        if (!explanations[i].empty())
            reporter.addHelpToError(errorIndices[i], "AI: " + explanations[i]);
    }
}

} // namespace first
