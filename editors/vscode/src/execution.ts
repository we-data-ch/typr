import * as fs from 'node:fs/promises';
import * as path from 'node:path';

export type StandaloneMode = 'temporary' | 'persistent';

export type ExecutionContext =
    | {
        kind: 'standalone';
        filePath: string;
        workingDirectory: string;
        mode: StandaloneMode;
    }
    | {
        kind: 'project';
        filePath: string;
        projectRoot: string;
        sourceDirectory: string;
        outputDirectory: string;
    };

export interface ExecutionCommand {
    command: string;
    args: string[];
    cwd: string;
}

async function pathHasType(filePath: string, type: 'file' | 'directory'): Promise<boolean> {
    try {
        const stats = await fs.stat(filePath);
        return type === 'file' ? stats.isFile() : stats.isDirectory();
    } catch (error) {
        if ((error as NodeJS.ErrnoException).code === 'ENOENT' ||
            (error as NodeJS.ErrnoException).code === 'ENOTDIR') {
            return false;
        }
        throw error;
    }
}

function isWithinDirectory(filePath: string, directory: string): boolean {
    const relativePath = path.relative(directory, filePath);
    return relativePath === '' ||
        (!relativePath.startsWith(`..${path.sep}`) &&
            relativePath !== '..' &&
            !path.isAbsolute(relativePath));
}

export async function resolveExecutionContext(
    filePath: string,
    mode: StandaloneMode
): Promise<ExecutionContext> {
    const absoluteFilePath = path.resolve(filePath);
    if (path.extname(absoluteFilePath) !== '.ty') {
        throw new Error('The active file must have a .ty extension.');
    }
    if (!await pathHasType(absoluteFilePath, 'file')) {
        throw new Error(`TypR file does not exist: ${absoluteFilePath}`);
    }

    let directory = path.dirname(absoluteFilePath);
    while (true) {
        const sourceDirectory = path.join(directory, 'TypR');
        const isProject = await Promise.all([
            pathHasType(path.join(directory, 'DESCRIPTION'), 'file'),
            pathHasType(path.join(directory, 'NAMESPACE'), 'file'),
            pathHasType(sourceDirectory, 'directory')
        ]);

        if (isProject.every(Boolean) && isWithinDirectory(absoluteFilePath, sourceDirectory)) {
            return {
                kind: 'project',
                filePath: absoluteFilePath,
                projectRoot: directory,
                sourceDirectory,
                outputDirectory: path.join(directory, 'R')
            };
        }

        const parentDirectory = path.dirname(directory);
        if (parentDirectory === directory) {
            break;
        }
        directory = parentDirectory;
    }

    return {
        kind: 'standalone',
        filePath: absoluteFilePath,
        workingDirectory: path.dirname(absoluteFilePath),
        mode
    };
}

export function resolveExecutionCommand(
    context: ExecutionContext,
    typrPath: string
): ExecutionCommand {
    if (context.kind === 'project') {
        return {
            command: typrPath,
            args: ['run'],
            cwd: context.projectRoot
        };
    }

    return {
        command: typrPath,
        args: context.mode === 'temporary'
            ? [context.filePath]
            : ['run', context.filePath],
        cwd: context.workingDirectory
    };
}
