#pragma once

#include "first/error_reporter.h"
#include <string>
#include <vector>

namespace first {

// Calls an LLM API to add human-friendly explanations to compiler errors.
//
// Supported providers (auto-detected from env vars, in priority order):
//   anthropic  — ANTHROPIC_API_KEY  → api.anthropic.com
//   openai     — OPENAI_API_KEY     → api.openai.com
//   deepseek   — DEEPSEEK_API_KEY   → api.deepseek.com  (OpenAI-compatible)
//   kimi       — MOONSHOT_API_KEY   → api.moonshot.cn   (OpenAI-compatible)
//
// Falls back silently if no key is found, libcurl is unavailable, or any
// network/parse failure occurs.
class AIErrorEnhancer {
public:
    enum class Provider { Anthropic, OpenAI, DeepSeek, Kimi, None };

    AIErrorEnhancer();

    // Override the auto-detected provider. "none" disables enhancement.
    // Returns false if name is unrecognised.
    bool setProvider(const std::string& name);

    // Override the model name (e.g. "gpt-4o", "deepseek-reasoner").
    void setModel(const std::string& model) { modelOverride_ = model; }

    // True if a key was found for the selected provider and libcurl is linked.
    bool isAvailable() const { return available_; }

    // Human-readable name of the active provider ("anthropic", "openai", …, "none").
    std::string providerName() const;

    // Enhance errors in-place: appends an AI explanation as a 'help:' note.
    void enhance(ErrorReporter& reporter);

private:
    Provider provider_;
    bool available_;
    std::string apiKey_;
    std::string modelOverride_;

    // Per-provider config ------------------------------------------------
    struct ProviderConfig {
        std::string endpoint;
        std::string defaultModel;
        // "anthropic" or "openai" (openai-compatible)
        std::string format;
    };
    static ProviderConfig configFor(Provider p);

    // HTTP POST — returns response body or empty string on failure.
    std::string httpPost(const std::string& url,
                         const std::string& jsonBody,
                         const std::vector<std::string>& headers);

    // Build request JSON for each wire format.
    std::string buildAnthropicBody(const std::string& model,
                                   const std::string& systemPrompt,
                                   const std::string& userPrompt);
    std::string buildOpenAIBody(const std::string& model,
                                const std::string& systemPrompt,
                                const std::string& userPrompt);

    // Extract assistant text from API response JSON.
    std::string extractAnthropicText(const std::string& responseJson);
    std::string extractOpenAIText(const std::string& responseJson);

    // Build the numbered error list sent to the model.
    std::string buildPrompt(const std::vector<CompilerError>& errors);

    // Parse "1. ...\n2. ...\n" into a vector of strings.
    std::vector<std::string> parseExplanations(const std::string& text, size_t expectedCount);
};

} // namespace first
