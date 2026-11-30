"use strict";
var __createBinding = (this && this.__createBinding) || (Object.create ? (function(o, m, k, k2) {
    if (k2 === undefined) k2 = k;
    var desc = Object.getOwnPropertyDescriptor(m, k);
    if (!desc || ("get" in desc ? !m.__esModule : desc.writable || desc.configurable)) {
      desc = { enumerable: true, get: function() { return m[k]; } };
    }
    Object.defineProperty(o, k2, desc);
}) : (function(o, m, k, k2) {
    if (k2 === undefined) k2 = k;
    o[k2] = m[k];
}));
var __setModuleDefault = (this && this.__setModuleDefault) || (Object.create ? (function(o, v) {
    Object.defineProperty(o, "default", { enumerable: true, value: v });
}) : function(o, v) {
    o["default"] = v;
});
var __importStar = (this && this.__importStar) || (function () {
    var ownKeys = function(o) {
        ownKeys = Object.getOwnPropertyNames || function (o) {
            var ar = [];
            for (var k in o) if (Object.prototype.hasOwnProperty.call(o, k)) ar[ar.length] = k;
            return ar;
        };
        return ownKeys(o);
    };
    return function (mod) {
        if (mod && mod.__esModule) return mod;
        var result = {};
        if (mod != null) for (var k = ownKeys(mod), i = 0; i < k.length; i++) if (k[i] !== "default") __createBinding(result, mod, k[i]);
        __setModuleDefault(result, mod);
        return result;
    };
})();
Object.defineProperty(exports, "__esModule", { value: true });
exports.activate = activate;
exports.deactivate = deactivate;
const fs = __importStar(require("fs"));
const os = __importStar(require("os"));
const path = __importStar(require("path"));
const vscode_1 = require("vscode");
const node_1 = require("vscode-languageclient/node");
let client;
function activate(context) {
    const binary = resolveBinary(context);
    if (!binary) {
        vscode_1.window.showErrorMessage('First Language: cannot locate first-lsp binary. ' +
            'Set "first.lspPath" in settings or reinstall the extension.');
        return;
    }
    const serverOptions = {
        command: binary,
        args: [],
        transport: node_1.TransportKind.stdio,
    };
    const clientOptions = {
        documentSelector: [{ scheme: 'file', language: 'first' }],
        synchronize: {
            fileEvents: vscode_1.workspace.createFileSystemWatcher('**/*.first'),
        },
        traceOutputChannel: vscode_1.window.createOutputChannel('First Language Server Trace'),
    };
    client = new node_1.LanguageClient('first-lsp', 'First Language Server', serverOptions, clientOptions);
    client.start();
    context.subscriptions.push(client);
}
function deactivate() {
    return client?.stop();
}
function resolveBinary(context) {
    // 1. Explicit user override
    const override = vscode_1.workspace.getConfiguration('first').get('lspPath');
    if (override && override.trim())
        return override.trim();
    // 2. Bundled binary (placed into bin/ by CI before packaging)
    const ext = os.platform() === 'win32' ? '.exe' : '';
    const bundled = context.asAbsolutePath(path.join('bin', `first-lsp${ext}`));
    if (fs.existsSync(bundled)) {
        // Ensure the binary is executable on Unix
        if (os.platform() !== 'win32') {
            try {
                fs.chmodSync(bundled, 0o755);
            }
            catch { /* ignore */ }
        }
        return bundled;
    }
    // 3. PATH — works for developers who built from source
    return 'first-lsp';
}
//# sourceMappingURL=extension.js.map