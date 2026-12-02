import * as assert from 'node:assert/strict';
import * as fs from 'node:fs/promises';
import * as os from 'node:os';
import * as path from 'node:path';
import { afterEach, test } from 'node:test';
import {
    resolveExecutionCommand,
    resolveExecutionContext
} from '../src/execution';

const temporaryDirectories: string[] = [];

afterEach(async () => {
    await Promise.all(temporaryDirectories.splice(0).map(directory =>
        fs.rm(directory, { recursive: true, force: true })
    ));
});

async function createWorkspace(): Promise<string> {
    const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'typr runner '));
    temporaryDirectories.push(directory);
    return directory;
}

test('standalone execution selects temporary or persistent CLI arguments', async () => {
    const workspace = await createWorkspace();
    const filePath = path.join(workspace, 'analysis file.ty');
    await fs.writeFile(filePath, '');

    const temporary = await resolveExecutionContext(filePath, 'temporary');
    assert.deepEqual(resolveExecutionCommand(temporary, 'typr'), {
        command: 'typr',
        args: [filePath],
        cwd: workspace
    });

    const persistent = await resolveExecutionContext(filePath, 'persistent');
    assert.deepEqual(resolveExecutionCommand(persistent, 'typr'), {
        command: 'typr',
        args: ['run', filePath],
        cwd: workspace
    });
});

test('project execution is resolved from the active TypR source file', async () => {
    const workspace = await createWorkspace();
    const projectRoot = path.join(workspace, 'nested project');
    const sourceDirectory = path.join(projectRoot, 'TypR');
    const filePath = path.join(sourceDirectory, 'modules', 'analysis.ty');
    await fs.mkdir(path.dirname(filePath), { recursive: true });
    await fs.mkdir(path.join(projectRoot, 'R'));
    await fs.writeFile(path.join(projectRoot, 'DESCRIPTION'), 'Package: example\n');
    await fs.writeFile(path.join(projectRoot, 'NAMESPACE'), '');
    await fs.writeFile(filePath, '');

    const context = await resolveExecutionContext(filePath, 'persistent');
    assert.equal(context.kind, 'project');
    assert.equal(context.kind === 'project' ? context.projectRoot : '', projectRoot);
    assert.equal(context.kind === 'project' ? context.sourceDirectory : '', sourceDirectory);
    assert.deepEqual(resolveExecutionCommand(context, 'typr'), {
        command: 'typr',
        args: ['run'],
        cwd: projectRoot
    });
});

test('files outside TypR or in unmarked folders stay standalone', async () => {
    const workspace = await createWorkspace();
    const projectRoot = path.join(workspace, 'project');
    const outsideFile = path.join(projectRoot, 'analysis.ty');
    await fs.mkdir(path.join(projectRoot, 'TypR'), { recursive: true });
    await fs.writeFile(path.join(projectRoot, 'DESCRIPTION'), 'Package: example\n');
    await fs.writeFile(path.join(projectRoot, 'NAMESPACE'), '');
    await fs.writeFile(outsideFile, '');

    const context = await resolveExecutionContext(outsideFile, 'temporary');
    assert.equal(context.kind, 'standalone');
});

test('invalid and missing source files are rejected', async () => {
    const workspace = await createWorkspace();
    await assert.rejects(
        resolveExecutionContext(path.join(workspace, 'missing.ty'), 'temporary'),
        /does not exist/
    );

    const otherFile = path.join(workspace, 'analysis.R');
    await fs.writeFile(otherFile, '');
    await assert.rejects(
        resolveExecutionContext(otherFile, 'temporary'),
        /\.ty extension/
    );
});
