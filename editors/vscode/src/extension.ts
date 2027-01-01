import * as vscode from 'vscode';
import {
    LanguageClient,
    LanguageClientOptions,
    ServerOptions
} from 'vscode-languageclient/node';
import {
    ExecutionContext,
    resolveExecutionCommand,
    resolveExecutionContext,
    StandaloneMode
} from './execution';
import { runInTerminal } from './runner';

let client: LanguageClient | undefined;
let outputChannel: vscode.OutputChannel;
let statusBarItems: vscode.StatusBarItem[] = [];
let runContextStatusBarItem: vscode.StatusBarItem | undefined;

export function activate(context: vscode.ExtensionContext) {
    outputChannel = vscode.window.createOutputChannel('typR');
    outputChannel.appendLine('typR extension activated');

    // Start LSP client if enabled
    const config = vscode.workspace.getConfiguration('typr');
    if (config.get<boolean>('enableLsp', true)) {
        startLanguageClient(context);
    }

    // Register commands
    context.subscriptions.push(
        vscode.commands.registerCommand('typr.check', () => runTyprCommand('check')),
        vscode.commands.registerCommand('typr.build', () => runTyprCommand('build')),
        vscode.commands.registerCommand('typr.run', () => runContextual()),
        vscode.commands.registerCommand('typr.runProject', () => runProject()),
        vscode.commands.registerCommand('typr.test', () => runTyprCommand('test')),
        vscode.commands.registerCommand('typr.checkFile', () => runTyprCommandOnFile('check')),
        vscode.commands.registerCommand('typr.buildFile', () => runTyprCommandOnFile('build')),
        vscode.commands.registerCommand('typr.testFile', () => runTyprCommandOnFile('test')),
        vscode.commands.registerCommand('typr.restartLsp', () => restartLanguageClient(context)),
        // Menu commands for status bar buttons
        vscode.commands.registerCommand('typr.showCheckMenu', () => showCommandMenu('check')),
        vscode.commands.registerCommand('typr.showBuildMenu', () => showCommandMenu('build')),
        vscode.commands.registerCommand('typr.showRunMenu', () => showCommandMenu('run')),
        vscode.commands.registerCommand('typr.showTestMenu', () => showCommandMenu('test'))
    );

    // Create status bar items
    createStatusBarItems(context);
    createRunContextStatusBarItem(context);
    void updateRunContext();
    context.subscriptions.push(
        vscode.window.onDidChangeActiveTextEditor(() => void updateRunContext()),
        vscode.tasks.onDidEndTaskProcess(event => {
            if (event.execution.task.definition.type === 'typrRunner' &&
                event.exitCode !== undefined &&
                event.exitCode !== 0) {
                vscode.window.showErrorMessage(
                    `TypR command failed with exit code ${event.exitCode}. See the TypR Runner terminal for details.`
                );
            }
        })
    );

    // Watch for configuration changes
    context.subscriptions.push(
        vscode.workspace.onDidChangeConfiguration(e => {
            if (e.affectsConfiguration('typr.enableLsp')) {
                const newConfig = vscode.workspace.getConfiguration('typr');
                if (newConfig.get<boolean>('enableLsp', true)) {
                    if (!client) {
                        startLanguageClient(context);
                    }
                } else {
                    stopLanguageClient();
                }
            }
            if (e.affectsConfiguration('typr.showStatusBarButtons')) {
                createStatusBarItems(context);
            }
            if (e.affectsConfiguration('typr.run.standaloneMode')) {
                void updateRunContext();
            }
        })
    );

    const projectWatcher = vscode.workspace.createFileSystemWatcher('**/{DESCRIPTION,NAMESPACE,TypR}');
    projectWatcher.onDidCreate(() => void updateRunContext(), null, context.subscriptions);
    projectWatcher.onDidDelete(() => void updateRunContext(), null, context.subscriptions);
    context.subscriptions.push(projectWatcher);

    outputChannel.appendLine('typR commands registered');
}

function startLanguageClient(context: vscode.ExtensionContext) {
    const config = vscode.workspace.getConfiguration('typr');
    const typrPath = config.get<string>('path', 'typr');

    const serverOptions: ServerOptions = {
        command: typrPath,
        args: ['lsp']
    };

    const clientOptions: LanguageClientOptions = {
        documentSelector: [{ scheme: 'file', language: 'typr' }],
        synchronize: {
            fileEvents: vscode.workspace.createFileSystemWatcher('**/*.ty')
        },
        outputChannel: outputChannel,
        traceOutputChannel: outputChannel,
        diagnosticCollectionName: 'typr'
    };

    client = new LanguageClient(
        'typrLanguageServer',
        'typR Language Server',
        serverOptions,
        clientOptions,
        false // Disable pull diagnostics (use push model only)
    );

    client.start().then(() => {
        outputChannel.appendLine('typR Language Server started');
    }).catch((error) => {
        outputChannel.appendLine(`Failed to start typR Language Server: ${error}`);
        vscode.window.showErrorMessage(
            `Failed to start typR Language Server. Make sure '${typrPath}' is installed and accessible.`
        );
    });

    context.subscriptions.push({
        dispose: () => {
            if (client) {
                client.stop();
            }
        }
    });
}

async function stopLanguageClient() {
    if (client) {
        await client.stop();
        client = undefined;
        outputChannel.appendLine('typR Language Server stopped');
    }
}

async function restartLanguageClient(context: vscode.ExtensionContext) {
    outputChannel.appendLine('Restarting typR Language Server...');
    await stopLanguageClient();
    startLanguageClient(context);
    vscode.window.showInformationMessage('typR Language Server restarted');
}

function getTyprPath(): string {
    const config = vscode.workspace.getConfiguration('typr');
    return config.get<string>('path', 'typr');
}

function getWorkspaceFolder(): string | undefined {
    const workspaceFolders = vscode.workspace.workspaceFolders;
    if (workspaceFolders && workspaceFolders.length > 0) {
        return workspaceFolders[0].uri.fsPath;
    }
    return undefined;
}

function getStandaloneMode(): StandaloneMode {
    const mode = vscode.workspace.getConfiguration('typr').get<string>(
        'run.standaloneMode',
        'temporary'
    );
    if (mode !== 'temporary' && mode !== 'persistent') {
        throw new Error(`Unsupported typr.run.standaloneMode value: ${mode}`);
    }
    return mode;
}

function getActiveTyprFile(): vscode.TextDocument | undefined {
    const document = vscode.window.activeTextEditor?.document;
    if (!document || document.languageId !== 'typr' ||
        document.uri.scheme !== 'file' ||
        !document.uri.fsPath.endsWith('.ty')) {
        return undefined;
    }
    return document;
}

async function saveActiveTyprFile(): Promise<vscode.TextDocument> {
    const document = getActiveTyprFile();
    if (!document) {
        throw new Error('Open a saved .ty file before running TypR.');
    }
    if (!await document.save()) {
        throw new Error(`Could not save ${document.uri.fsPath}; execution was cancelled.`);
    }
    return document;
}

async function resolveContextForDocument(document: vscode.TextDocument): Promise<ExecutionContext> {
    return resolveExecutionContext(document.uri.fsPath, getStandaloneMode());
}

async function updateRunContext(): Promise<void> {
    const document = getActiveTyprFile();
    if (!document) {
        await vscode.commands.executeCommand('setContext', 'typr.projectAvailable', false);
        runContextStatusBarItem?.hide();
        return;
    }

    try {
        const context = await resolveContextForDocument(document);
        await vscode.commands.executeCommand(
            'setContext',
            'typr.projectAvailable',
            context.kind === 'project'
        );
        if (runContextStatusBarItem) {
            runContextStatusBarItem.text = context.kind === 'project'
                ? `$(folder) Project execution — ${pathBasename(context.projectRoot)}`
                : '$(play) Standalone execution';
            runContextStatusBarItem.tooltip = context.kind === 'project'
                ? `TypR: Project execution — ${context.projectRoot}`
                : 'TypR: Standalone execution';
            runContextStatusBarItem.show();
        }
    } catch (error) {
        const message = error instanceof Error ? error.message : String(error);
        outputChannel.appendLine(
            `Could not resolve TypR execution context for ${document.uri.fsPath}: ${message}`
        );
        await vscode.commands.executeCommand('setContext', 'typr.projectAvailable', false);
        runContextStatusBarItem?.hide();
    }
}

function pathBasename(filePath: string): string {
    return filePath.replace(/[\\/]+$/, '').split(/[\\/]/).pop() || filePath;
}

async function runContextual(): Promise<void> {
    await runWithContext(false);
}

async function runProject(): Promise<void> {
    await runWithContext(true);
}

async function runWithContext(projectOnly: boolean): Promise<void> {
    try {
        const document = await saveActiveTyprFile();
        const context = await resolveContextForDocument(document);
        if (projectOnly && context.kind !== 'project') {
            throw new Error('The active .ty file is not inside the TypR/ source directory of a TypR project.');
        }

        const command = resolveExecutionCommand(context, getTyprPath());
        const description = context.kind === 'project'
            ? `Project execution — ${context.projectRoot}`
            : 'Standalone execution';
        outputChannel.appendLine(`TypR: ${description}`);
        outputChannel.appendLine(`Running ${command.command} ${command.args.join(' ')} in ${command.cwd}`);
        await runInTerminal(command);
        void updateRunContext();
    } catch (error) {
        const message = error instanceof Error ? error.message : String(error);
        vscode.window.showErrorMessage(message);
    }
}

async function runTyprCommand(command: 'check' | 'build' | 'test') {
    const typrPath = getTyprPath();
    const workspaceFolder = getWorkspaceFolder();

    if (!workspaceFolder) {
        vscode.window.showErrorMessage('No workspace folder open. Please open a folder containing your typR project.');
        return;
    }

    const terminal = getOrCreateTerminal();
    terminal.show();
    terminal.sendText(`cd "${workspaceFolder}" && ${typrPath} ${command}`);

    outputChannel.appendLine(`Running: ${typrPath} ${command} in ${workspaceFolder}`);
}

async function runTyprCommandOnFile(command: 'check' | 'build' | 'test') {
    const editor = vscode.window.activeTextEditor;
    
    if (!editor) {
        vscode.window.showErrorMessage('No active editor. Please open a .ty file.');
        return;
    }

    const document = editor.document;
    
    if (document.languageId !== 'typr') {
        vscode.window.showErrorMessage('Current file is not a typR file (.ty).');
        return;
    }

    // Save the file before running
    if (document.isDirty) {
        await document.save();
    }

    const filePath = document.uri.fsPath;
    const typrPath = getTyprPath();

    const terminal = getOrCreateTerminal();
    terminal.show();
    terminal.sendText(`${typrPath} ${command} "${filePath}"`);

    outputChannel.appendLine(`Running: ${typrPath} ${command} "${filePath}"`);
}

let typrTerminal: vscode.Terminal | undefined;

function getOrCreateTerminal(): vscode.Terminal {
    // Check if our terminal still exists
    if (typrTerminal) {
        const terminals = vscode.window.terminals;
        if (terminals.includes(typrTerminal)) {
            return typrTerminal;
        }
    }

    // Create a new terminal
    typrTerminal = vscode.window.createTerminal({
        name: 'typR',
        iconPath: new vscode.ThemeIcon('terminal')
    });

    return typrTerminal;
}

// Status bar button definitions
interface ToolButton {
    command: string;
    tooltip: string;
    icon: string;
    text: string;
}

const toolButtons: ToolButton[] = [
    { command: 'typr.showCheckMenu', tooltip: 'typR Check', icon: '$(checklist)', text: 'Check' },
    { command: 'typr.showBuildMenu', tooltip: 'typR Build', icon: '$(package)', text: 'Build' },
    { command: 'typr.showRunMenu', tooltip: 'typR Run', icon: '$(play)', text: 'Run' },
    { command: 'typr.showTestMenu', tooltip: 'typR Test', icon: '$(beaker)', text: 'Test' }
];

function createStatusBarItems(context: vscode.ExtensionContext) {
    // Dispose existing items
    statusBarItems.forEach(item => item.dispose());
    statusBarItems = [];

    const config = vscode.workspace.getConfiguration('typr');
    if (!config.get<boolean>('showStatusBarButtons', true)) {
        return;
    }

    // Create status bar items with priority to keep them grouped
    // Higher priority = more to the left
    let priority = 100;
    
    for (const button of toolButtons) {
        const item = vscode.window.createStatusBarItem(
            vscode.StatusBarAlignment.Left,
            priority--
        );
        item.command = button.command;
        item.tooltip = button.tooltip;
        item.text = `${button.icon} ${button.text}`;
        context.subscriptions.push(item);
        statusBarItems.push(item);
    }

    // Update visibility based on active editor
    updateStatusBarVisibility();

    // Listen for editor changes
    context.subscriptions.push(
        vscode.window.onDidChangeActiveTextEditor(() => updateStatusBarVisibility())
    );
}

function createRunContextStatusBarItem(context: vscode.ExtensionContext) {
    runContextStatusBarItem?.dispose();
    runContextStatusBarItem = vscode.window.createStatusBarItem(
        vscode.StatusBarAlignment.Left,
        90
    );
    runContextStatusBarItem.command = 'typr.run';
    context.subscriptions.push(runContextStatusBarItem);
}

function updateStatusBarVisibility() {
    const editor = vscode.window.activeTextEditor;
    const isTyprFile = editor?.document.languageId === 'typr';

    for (const item of statusBarItems) {
        if (isTyprFile) {
            item.show();
        } else {
            item.hide();
        }
    }
    if (!isTyprFile) {
        runContextStatusBarItem?.hide();
    }
}

async function showCommandMenu(command: 'check' | 'build' | 'run' | 'test') {
    const commandLabels: Record<string, string> = {
        check: 'Check',
        build: 'Build',
        run: 'Run',
        test: 'Test'
    };

    let items: vscode.QuickPickItem[];
    if (command === 'run') {
        items = [
            {
                label: '$(play) Run',
                description: 'TypR: Run',
                detail: 'Run the current file or its project, depending on context'
            }
        ];
        const document = getActiveTyprFile();
        if (document) {
            try {
                if ((await resolveContextForDocument(document)).kind === 'project') {
                    items.push({
                        label: '$(folder) Run Project',
                        description: 'typr run',
                        detail: 'Run the project containing the current file'
                    });
                }
            } catch (error) {
                const message = error instanceof Error ? error.message : String(error);
                vscode.window.showErrorMessage(message);
                return;
            }
        }
    } else {
        items = [
            {
                label: `$(folder) ${commandLabels[command]} Project`,
                description: `typr ${command}`,
                detail: 'Run on the entire project'
            },
            {
                label: `$(file) ${commandLabels[command]} Current File`,
                description: `typr ${command} [current file]`,
                detail: 'Run on the currently open file'
            }
        ];
    }

    const selected = await vscode.window.showQuickPick(items, {
        placeHolder: `Select ${commandLabels[command]} target`
    });

    if (!selected) {
        return;
    }

    if (command === 'run') {
        if (selected.label.includes('Project')) {
            await runProject();
        } else {
            await runContextual();
        }
    } else if (selected.label.includes('Project')) {
        await runTyprCommand(command);
    } else {
        await runTyprCommandOnFile(command);
    }
}

export function deactivate(): Thenable<void> | undefined {
    // Dispose status bar items
    statusBarItems.forEach(item => item.dispose());
    statusBarItems = [];
    runContextStatusBarItem?.dispose();
    runContextStatusBarItem = undefined;

    if (!client) {
        return undefined;
    }
    outputChannel.appendLine('typR extension deactivated');
    return client.stop();
}
