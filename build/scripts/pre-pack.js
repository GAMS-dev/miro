/* eslint-disable no-console */
import path from 'node:path';
import fs from 'fs-extra';
import { execa } from 'execa';
import https from 'node:https';

const buildDocker = process.argv[2] === '--docker';

const buildConfig = JSON.parse(fs.readFileSync('build-config.json'));

const runRScript = async (args, env) => {
  const subproc = execa(
    process.platform === 'win32'
      ? path.join('.', 'r', 'bin', 'Rscript')
      : 'Rscript',
    args,
    { env },
  );
  subproc.stderr.pipe(process.stderr);
  subproc.stdout.pipe(process.stderr);
  await subproc;
};

const tryPrepareR = async () => {
  try {
    await runRScript(
      [path.join('.', 'build', 'scripts', 'install-packages.R')],
      {
        LIB_PATH: path.join('.', 'r', 'library'),
        BUILD_DOCKER: buildDocker ? 'true' : 'false',
      },
    );
  } catch (e) {
    console.log(`Problems installing R packages. Error message: ${e.message}`);
    process.exit(1);
  }
  try {
    await runRScript([
      path.join('.', 'build', 'scripts', 'compile-r.R'),
      'src',
      path.join('build', 'bytecode'),
    ]);
  } catch (e) {
    console.log(`Problems byte-compiling R sources. Error message: ${e.message}`);
    process.exit(1);
  }
};
const getRVersion = async (rPath) => {
  try {
    const { stdout } = await execa(rPath, ['-e', 'R.version.string']);
    const version = stdout.split(' ')[3];
    return version;
  } catch (error) {
    console.error('Error getting R version:', error);
    return null;
  }
};
(async () => {
  let rExists = false;
  if (!fs.existsSync(path.join('.', 'r'))) {
    fs.mkdirSync(path.join('.', 'r'));
  } else {
    let rPath = 'Rscript';
    if (process.platform === 'win32') {
      rPath = path.join('.', 'r', 'bin', 'Rscript');
    }
    const installedRVersion = await getRVersion(rPath);
    if (installedRVersion === buildConfig.rVersion) {
      console.log('R already exists. Skipping installation.');
      rExists = true;
    } else {
      console.log(
        `R already exists but with a different version (${installedRVersion}) than in build config (${buildConfig.rVersion}). Reinstalling...`,
      );
    }
  }
  if (process.platform === 'win32' && !rExists) {
    try {
      console.log('Installing R...');
      const file = fs.createWriteStream(path.join('r', 'latest_r.exe'));
      https
        .get(
          `https://cloud.r-project.org/bin/windows/base/R-${buildConfig.rVersion}-win.exe`,
          (response) => {
            response.pipe(file);

            file.on('finish', () => {
              file.close(async () => {
                const subproc = execa('innoextract', ['-e', 'latest_r.exe'], {
                  cwd: path.join('.', 'r'),
                });
                subproc.stderr.pipe(process.stderr);
                subproc.stdout.pipe(process.stderr);
                await subproc;
                try {
                  await fs.move(
                    path.join('.', 'r', 'app'),
                    path.join('.', 'r-tmp'),
                    {
                      overwrite: true,
                    },
                  );
                  await fs.move(path.join('.', 'r-tmp'), path.join('.', 'r'), {
                    overwrite: true,
                  });
                } catch (e) {
                  console.log(
                    `Problems moving R. Error message: ${e.message}`,
                  );
                  fs.remove(path.join('.', 'r')).catch((err) => {
                    console.error(err);
                  });
                  process.exit(1);
                }
                try {
                  await tryPrepareR();
                } catch (e) {
                  console.log(
                    `Problems installing R packages. Error message: ${e.message}`,
                  );
                  process.exit(1);
                }
              });
            });
          },
        )
        .on('error', async (e) => {
          console.log(`Problems installing R. Error message: ${e.message}`);
          fs.remove(path.join('.', 'r')).catch((err) => {
            console.error(err);
          });
          process.exit(1);
        });
    } catch (e) {
      console.log(`Problems installing R. Error message: ${e.message}`);
      fs.remove(path.join('.', 'r')).catch((err) => {
        console.error(err);
      });
      process.exit(1);
    }
  } else {
    if (process.platform === 'darwin' && !rExists) {
      try {
        const subproc = execa(
          path.join('.', 'build', 'scripts', 'get-r-mac.sh'),
          {
            shell: true,
            env: {
              R_BASE_VERSION: buildConfig.rVersion,
            },
          },
        );
        subproc.stderr.pipe(process.stderr);
        subproc.stdout.pipe(process.stderr);
        await subproc;
      } catch (e) {
        console.log(`Problems installing R. Error message: ${e.message}`);
        process.exit(1);
      }
    }
    try {
      await tryPrepareR();
    } catch (e) {
      console.log(
        `Problems installing R packages. Error message: ${e.message}`,
      );
      process.exit(1);
    }
  }
  if (buildDocker && process.argv[3] === '--ci') {
    try {
      console.log('Building CI Docker image...');
      let subprocCi = execa('docker', [
        'build',
        '--build-arg',
        `GAMS_MAJOR=${buildConfig.gamsVersion.split('.')[0]}`,
        '--build-arg',
        `GAMS_MINOR=${buildConfig.gamsVersion.split('.')[1]}`,
        '--build-arg',
        `GAMS_MAINT=${buildConfig.gamsVersion.split('.')[2]}`,
        '--build-arg',
        `R_BASE_VERSION=${buildConfig.rVersion}`,
        '-t',
        'gamsmiro-ci',
        '-f',
        'ci/build/ci-images/Dockerfile',
        '.',
      ]);
      subprocCi.stderr.pipe(process.stderr);
      subprocCi.stdout.pipe(process.stderr);
      await subprocCi;
      subprocCi = execa('docker', [
        'build',
        '-t',
        'gamsmiro-server-ci',
        '-f',
        'ci/build/ci-images/Dockerfile-server-tests',
        '.',
      ]);
      subprocCi.stderr.pipe(process.stderr);
      subprocCi.stdout.pipe(process.stderr);
      await subprocCi;
    } catch (e) {
      console.log(
        `Problems building CI Docker image. Error message: ${e.message}`,
      );
      process.exit(1);
    }
  }
})();
