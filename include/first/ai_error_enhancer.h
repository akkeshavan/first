#pragma once

#include "first/error_reporter.h"
#include <string>
#include <vector>

namespace first {

// Calls the Anthropic API to add human-friendly explanations to compiler errors.
// Requires ANTHROPIC_API_KEY env var. Falls back silently if unavailable or on
// any network/parse failure.
class AIErrorEnhancer {
public:
    AIErrorEnhancer();

    // True if ANTHROPIC_API_KEY is set and libcurl is available.
    bool isAvailable() const { return available_; }

    // Enhance errors in-place: adds an AI-generated explanation as a 'help' note.
    // No-ops if !isAvailable() or errors is empty.
    void enhance(ErrorReporter& reporter);

private:
    bool available_;
    std::string apiKey_;

    // HTTP POST — returns response body or empty string on failure.
    std::string httpPost(const std::string& url,
                         const std::string& jsonBody,
                         const std::vector<std::string>& headers);

    // Build the user-message text from a list of errors.
    std::string buildPrompt(const std::vector<CompilerError>& errors);

    // Extract the assistant's text from the API JSON response.
    std::string extractText(const std::string& responseJson);

    // Parse numbered lines "1. ...\n2. ...\n" into a vector of strings.
    std::vector<std::string> parseExplanations(const std::string& text, size_t expectedCount);
};

} // namespace first
