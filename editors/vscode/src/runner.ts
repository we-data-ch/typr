import * as fs from 'node:fs/promises';
import * as path from 'node:path';
import { constants } from 'node:fs';
import * as vscode from 'vscode';
import { ExecutionCommand } from './execution';

async function executableExists(filePath: string): Promise<boolean> {
    try {
        const [stats] = await Promise.all([
            fs.stat(filePath),
            fs.access(filePath, process.platform === 'win32' ? constants.F_OK : constants.X_OK)
        ]);
        return stats.isFile();
    } catch (error) {
        const code = (error as NodeJS.ErrnoException).code;
        if (code === 'ENOENT' || code === 'ENOTDIR' || code === 'EACCES' || code === 'EPERM') {
            return false;
        }
        throw error;
    }
}

async function assertExecutableAvailable(command: string, cwd: string): Promise<void> {
    const hasPath = path.isAbsolute(command) ||
        command.includes(path.sep) ||
        (process.platform === 'win32' && command.includes('/'));
    const pathEntries = hasPath
        ? [path.resolve(cwd, command)]
        : (process.env.PATH ?? '').split(path.delimiter)
            .filter(Boolean)
            .map(directory => path.resolve(cwd, directory, command));
    const extensions = process.platform === 'win32'
        ? (process.env.PATHEXT ?? '.COM;.EXE;.BAT;.CMD').split(';')
        : [''];

    for (const entry of pathEntries) {
        const candidates = process.platform === 'win32' && !path.extname(entry)
            ? [entry, ...extensions.map(extension => `${entry}${extension}`)]
            : [entry];
        for (const candidate of candidates) {
            if (await executableExists(candidate)) {
                return;
            }
        }
    }

    throw new Error(
        `TypR executable '${command}' was not found or is not executable. Check the typr.path setting.`
    );
}

export async function runInTerminal(command: ExecutionCommand): Promise<vscode.TaskExecution> {
    await assertExecutableAvailable(command.command, command.cwd);

    const task = new vscode.Task(
        { type: 'typrRunner' },
        vscode.TaskScope.Global,
        'TypR Runner',
        'TypR',
        new vscode.ProcessExecution(command.command, command.args, {
            cwd: command.cwd
        }),
        []
    );
    task.presentationOptions = {
        reveal: vscode.TaskRevealKind.Always,
        panel: vscode.TaskPanelKind.Dedicated,
        clear: false,
        echo: true,
        focus: true,
        showReuseMessage: false
    };

    return vscode.tasks.executeTask(task);
}
