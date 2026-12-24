import * as fs from 'fs';
import * as os from 'os';
import * as path from 'path';
import { ExtensionContext, workspace, window } from 'vscode';
import {
    LanguageClient,
    LanguageClientOptions,
    ServerOptions,
    TransportKind,
} from 'vscode-languageclient/node';

let client: LanguageClient | undefined;

export function activate(context: ExtensionContext): void {
    const binary = resolveBinary(context);
    if (!binary) {
        window.showErrorMessage(
            'First Language: cannot locate first-lsp binary. ' +
            'Set "first.lspPath" in settings or reinstall the extension.'
        );
        return;
    }

    const serverOptions: ServerOptions = {
        command: binary,
        args: [],
        transport: TransportKind.stdio,
    };

    const clientOptions: LanguageClientOptions = {
        documentSelector: [{ scheme: 'file', language: 'first' }],
        synchronize: {
            fileEvents: workspace.createFileSystemWatcher('**/*.first'),
        },
        traceOutputChannel: window.createOutputChannel('First Language Server Trace'),
    };

    client = new LanguageClient(
        'first-lsp',
        'First Language Server',
        serverOptions,
        clientOptions
    );

    client.start();
    context.subscriptions.push(client);
}

export function deactivate(): Thenable<void> | undefined {
    return client?.stop();
}

function resolveBinary(context: ExtensionContext): string | undefined {
    // 1. Explicit user override
    const override = workspace.getConfiguration('first').get<string>('lspPath');
    if (override && override.trim()) return override.trim();

    // 2. Bundled platform binary
    const platform = os.platform();   // 'darwin' | 'linux' | 'win32'
    const arch     = os.arch();       // 'arm64'  | 'x64'
    const ext      = platform === 'win32' ? '.exe' : '';

    // Map to the binary name we bundle: first-lsp-<platform>-<arch>
    const name = `first-lsp-${platform}-${arch}${ext}`;
    const bundled = context.asAbsolutePath(path.join('bin', name));
    if (fs.existsSync(bundled)) {
        if (platform !== 'win32') {
            try { fs.chmodSync(bundled, 0o755); } catch { /* ignore */ }
        }
        return bundled;
    }

    // 3. PATH — works for developers who built from source
    return 'first-lsp';
}
