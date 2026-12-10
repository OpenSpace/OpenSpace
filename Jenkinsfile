// OpenSpace CI pipeline
//
// Required plugins: Pipeline, Git, Docker Pipeline, Warnings Next Generation, JUnit,
//                   Workspace Cleanup

def url = 'https://github.com/OpenSpace/OpenSpace'
def branch = env.BRANCH_NAME

// The CHANGE_BRANCH only exists if we are building a PR branch in which case it returns
// the original branch
if (env.CHANGE_BRANCH) {
  branch = env.CHANGE_BRANCH
}

// Checks out the repository with all of its submodules. In contrast to a manual
// `git clone`, this reports the commit and the changelog back to Jenkins
def scmConfig = scmGit(
  userRemoteConfigs: [[url: url]],
  branches: [[name: "*/${branch}"]],
  extensions: [
    cleanBeforeCheckout(),
    cloneOption(shallow: true, depth: 1, noTags: true, timeout: 30)
  ]
)

// The Linux builds use every `<name>.Dockerfile` in the build folder of the docker
// repository. A separate job makes sure that every machine with the `linux-docker` label
// has an image called `openspace-<name>` for each of them
def dockerScmConfig = scmGit(
  userRemoteConfigs: [[url: 'https://github.com/OpenSpace/docker']],
  branches: [[name: '*/master']],
  extensions: [
    cloneOption(shallow: true, depth: 1, noTags: true, timeout: 5)
  ]
)

//
// Pipeline start
//

def dockerfiles = []
node('linux-docker') {
  // The docker repository is checked out into its own folder, as the workspace might
  // still contain files from an OpenSpace build that were created as root
  dir('docker') {
    stage('linux/images') {
      checkout(scm: dockerScmConfig, changelog: false, poll: false)
      dockerfiles = sh(
        script: 'basename -s .Dockerfile build/*.Dockerfile',
        label: 'Find Dockerfiles',
        returnStdout: true
      ).tokenize('\n')
    }
    deleteDir()
  }
} // node('linux-docker')

def builds = [:]

builds['tools'] = {
  node('tools') {
    stage('tools/scm') {
      checkout scmConfig
    }
    stage('tools/cppcheck') {
      sh(
        script: 'cppcheck --enable=all --xml --xml-version=2 -i ext --suppressions-list=support/cppcheck/suppressions.txt include modules src tests 2> cppcheck.xml',
        label: 'CPPCheck'
      )
      recordIssues(id: 'tools-cppcheck', tool: cppCheck(pattern: 'cppcheck.xml'))
    }
    cleanWs()
  } // node('tools')
}

// Every image is built in its own container on any of the machines with the
// `linux-docker` label. Each executor of these machines builds one image at a time and
// the next queued build goes to whichever executor becomes available first
for (dockerfile in dockerfiles) {
  // Copy everything the closure needs out of the loop variable, so that every closure
  // captures its own image
  def name = "linux-${dockerfile}"
  def image = "openspace-${dockerfile}"
  def useGcc = dockerfile.contains('gcc')

  // The container runs as root as the vcpkg checkout in the image is owned by root and
  // is updated and written to during the build. Git refuses to work in the workspace,
  // which is owned by the agent's user, unless it is marked as safe. Every image keeps
  // its vcpkg binaries in its own folder of the machine's shared cache volume
  def containerArgs = [
    '-u root',
    '-e GIT_CONFIG_COUNT=1',
    '-e GIT_CONFIG_KEY_0=safe.directory',
    '-e GIT_CONFIG_VALUE_0=*',
    '-v vcpkg-cache:/mnt/vcpkg-cache',
    "-e VCPKG_DEFAULT_BINARY_CACHE=/mnt/vcpkg-cache/${dockerfile}",
    '-e VCPKG_DOWNLOADS=/mnt/vcpkg-downloads'
  ].join(' ')

  builds[name] = {
    node('linux-docker') {
      // The downloaded sources are kept between builds, but every executor has its own
      // volume for them. vcpkg names its partial downloads after its process id, which
      // is not unique between containers, so concurrent builds sharing one volume could
      // write to the same partial file
      def downloadsVolume = "vcpkg-downloads-${env.EXECUTOR_NUMBER}:/mnt/vcpkg-downloads"
      docker.image(image).inside("${containerArgs} -v ${downloadsVolume}") {
        try {
          // The checkout happens inside the container as well, so that it can clean up
          // files that a previous build created as root if that build was interrupted
          // before it could restore their ownership
          stage("${name}/scm") {
            checkout scmConfig
          }

          stage("${name}/build") {
            sh(script: 'mkdir -p "$VCPKG_DEFAULT_BINARY_CACHE"', label: 'Prepare vcpkg cache')
            sh(script: 'cmake --preset linux-makefiles-release', label: 'Configure')
            // The number of compile jobs can be set per machine through a `BUILD_JOBS`
            // environment variable on the node, so that the executors times the jobs
            // fits the machine's cores and memory
            sh(script: 'cmake --build --preset linux-makefiles-release --parallel "${BUILD_JOBS:-6}"', label: 'Compile')
            recordIssues(id: name, tool: useGcc ? gcc() : clang())
          }

          stage("${name}/test") {
            timeout(time: 15, unit: 'MINUTES') {
              sh(
                script: 'xvfb-run --auto-servernum ctest --preset linux-makefiles-release --output-junit test-results.xml',
                label: 'Run unit tests',
                returnStatus: true
              )
            }
            junit(testResults: '**/test-results.xml', keepLongStdio: true)
          }
        }
        finally {
          // Hand the files that were created as root back to the agent's user so
          // that the workspace can be cleaned outside of the container
          sh(script: 'chown -R "$(stat -c %u:%g .)" .', label: 'Restore ownership')
        }
      }
      cleanWs()
    } // node('linux-docker')
  }
}

builds['windows_msvc'] = {
  node('windows') {
    stage('windows-msvc/scm') {
      checkout scmConfig
    }

    stage('windows-msvc/build') {
      bat(script: 'cmake --preset windows-msvc', label: 'Configure')
      // Same as for Linux, the number of compile jobs can be set per machine through a
      // `BUILD_JOBS` environment variable on the node. cmd expands `%BUILD_JOBS%` when it
      // reads a line, so the default has to be set on a line of its own
      bat(
        script: '''
          if not defined BUILD_JOBS set BUILD_JOBS=8
          cmake --build --preset windows-msvc --parallel %BUILD_JOBS%
        ''',
        label: 'Compile'
      )
      recordIssues(id: 'windows-msvc', tool: msBuild())
    }

    if (env.RUN_UNIT_TESTS == 'true') {
      stage('windows-msvc/test') {
        timeout(time: 15, unit: 'MINUTES') {
          bat(
            script: 'ctest --preset windows-msvc --output-junit test-results.xml',
            label: 'Run unit tests',
            returnStatus: true
          )
        }
        junit(testResults: '**/test-results.xml', keepLongStdio: true)
      }
    }
    cleanWs()
  } // node('windows')
}

parallel builds
