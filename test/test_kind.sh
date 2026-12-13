#!/usr/bin/env bash
# Runs the sidecar of deploy/sidecar/pod.yaml in a kind cluster: the application
# container reads a backup through the mount of the sidecar. Then the same backup
# through the CSI plugin (deploy/csi), into pods that are not privileged. Needs
# docker, kind, kubectl and helm. Nothing is mounted from this machine into containers, so the docker
# daemon may be remote.
#   bash test/test_kind.sh
# LXR_KIND_VIA_NODE_IP=1  for a job that runs in a container itself
# LXR_KIND_KEEP=1         keeps the cluster afterwards

set -eu
cd "$(dirname "$0")/.."

CLUSTER=lxr-it
NODE="${CLUSTER}-control-plane"
IMAGE=lxr-mount:it
CSI_IMAGE=lxr-csi:it
BUILD=lxr-build:it
POD=lxr-sidecar-example
BASE="ghcr.io/elykseer/elykseer-ml-base:$(sed -n 's/^ARG BASE_VERSION=//p' docker/Dockerfile)"
WORK="$(mktemp -d)"
NFAIL=0
K() { kubectl --context "kind-${CLUSTER}" "$@"; }

cleanup() {
  local rc=$?
  if { [ "${rc}" -ne 0 ] || [ "${NFAIL}" -gt 0 ]; } && K get pod "${POD}" > /dev/null 2>&1; then
    echo "--- pod"; K describe pod "${POD}" 2>/dev/null | tail -n 30 || true
    echo "--- sidecar log"; K logs "${POD}" -c lxr-mount --tail=30 2>/dev/null || true
  fi
  if { [ "${rc}" -ne 0 ] || [ "${NFAIL}" -gt 0 ]; } && K -n lxr-system get ds lxr-csi-node > /dev/null 2>&1; then
    echo "--- plugin log"; K -n lxr-system logs ds/lxr-csi-node -c driver --tail=40 2>/dev/null || true
    for p in csi-pv csi-inline; do K describe pod "$p" 2>/dev/null | tail -n 12 || true; done
  fi
  [ "${LXR_KIND_KEEP:-0}" = 1 ] || kind delete cluster --name "${CLUSTER}" > /dev/null 2>&1 || true
  rm -rf "${WORK}"
}
trap cleanup EXIT

# why the cluster did not come up. The host may run other things: nothing of
# them is printed
diagnose() {
  echo "--- docker daemon"
  docker info --format 'version {{.ServerVersion}}, cgroup v{{.CgroupVersion}} ({{.CgroupDriver}}), {{.NCPU}} cpus, {{.MemTotal}} bytes of memory, {{.ContainersRunning}} containers running'
  echo "--- node"
  docker exec "${NODE}" sh -c '
    uname -r; df -h /var | tail -n 1; grep -E "MemAvailable|SwapFree" /proc/meminfo
    grep . /proc/sys/fs/inotify/max_user_*
    echo "filesystem of /var/lib/containerd: $(stat -f -c %T /var/lib/containerd)"
    echo "cgroup: $(stat -f -c %T /sys/fs/cgroup), type $(cat /sys/fs/cgroup/cgroup.type 2>/dev/null || echo root)"
    echo "controllers: $(cat /sys/fs/cgroup/cgroup.controllers), enabled below: $(cat /sys/fs/cgroup/cgroup.subtree_control)"
    echo "--- static pods"; ls /etc/kubernetes/manifests
    echo "--- sandboxes and containers"; crictl pods; crictl ps -a
    # the first of each kind of error: the later ones follow from them
    first() { awk "{ k = \$0; sub(/^.*[]]: /, \"\", k); sub(/^[EW][0-9]+ [0-9:.]+ +[0-9]+ /, \"\", k); sub(/time=\"[^\"]*\" /, \"\", k); k = substr(k, 1, 60) } !seen[k]++" | head -n "$1" | cut -c 17-700; }
    echo "--- containerd, first errors"
    journalctl -u containerd --no-pager | grep -E "level=(error|fatal)" | first 12
    echo "--- kubelet, first errors"
    journalctl -u kubelet --no-pager | grep -E ": E[0-9]{4} |level=error" | grep -vE "not registered yet|current node from lister|connection refused" | first 20
    echo "--- images in the node"; crictl images | head -n 20
    echo "--- kubelet, around the static pods"
    journalctl -u kubelet --no-pager | grep -iE "static|sandbox|container|image|pull|cgroup|oci|runc" | grep -vE "not registered yet|connection refused" | head -n 25 | cut -c 17-500
    echo "--- containerd, last lines"; journalctl -u containerd --no-pager | tail -n 20 | cut -c 17-500
    for c in kube-apiserver etcd; do
      echo "--- $c"; tail -n 15 /var/log/containers/$c-*.log 2>/dev/null
    done' || true
}

check() {
  local desc=$1; shift
  if "$@"; then echo "  ok    ${desc}"; else echo "  FAIL  ${desc}"; NFAIL=$((NFAIL + 1)); fi
}

echo "images"
docker build -q -f docker/Dockerfile.mount --build-arg "BASE_IMAGE=${BASE}" -t "${IMAGE}" . > /dev/null
docker build -q -f docker/Dockerfile.mount --build-arg "BASE_IMAGE=${BASE}" --target build -t "${BUILD}" . > /dev/null
docker build -q -f docker/Dockerfile.csi --build-arg "MOUNT_IMAGE=${IMAGE}" -t "${CSI_IMAGE}" . > /dev/null

echo "test data"
# a database and, as the only place with the chunks, the directory of a sink
docker run --rm "${BUILD}" bash -ec '
  eval "$(opam env)"
  dune build bin/lxr_backup.exe bin/lxr_keyring.exe >&2
  B="$PWD/_build/default/bin"
  # keys of the meta data: a signer, and a reader whose private key the sidecar gets
  export GNUPGHOME=$(mktemp -d /tmp/lxrk.XXXXXX)
  for n in writer reader recovery; do
    gpg --batch --pinentry-mode loopback --passphrase "" --quick-gen-key $n default default never > /dev/null 2>&1
  done
  fpr() { gpg --batch --with-colons --list-keys "=$1" 2> /dev/null | awk -F: "\$1==\"fpr\"{print \$10; exit}"; }
  export LXR_SIGNER=$(fpr writer)
  mkdir -p /tmp/data/src/sub && cd /tmp/data
  head -c 9000000 /dev/urandom > src/big
  echo hello > src/sub/hello
  : > src/empty
  ln -s sub/hello src/link
  "$B/lxr_keyring.exe" init -d db -i kindtest --recipient $(fpr reader) --recipient $(fpr recovery) >&2
  "$B/lxr_backup.exe" -x sink -d db -n 16 -i kindtest -D src -R >&2
  mkdir keys
  gpg --batch --armor --export-secret-keys $(fpr reader) > keys/reader.asc 2> /dev/null
  gpg --batch --armor --export $LXR_SIGNER > keys/signer.asc
  echo $LXR_SIGNER > signer.fpr
  gpgconf --kill all
  md5sum src/big src/sub/hello src/empty > sums
  echo "{ \"sinks\": [ { \"type\": \"FS\", \"name\": \"s\", \"credentials\": { \"user\": \"*\" }, \"access\": { \"basepath\": \"/repo/sink\" } } ] }" > sinks.json
  tar czf - db sink sums sinks.json keys signer.fpr' > "${WORK}/data.tgz"
tar xzf "${WORK}/data.tgz" -C "${WORK}" sums sinks.json keys signer.fpr

echo "cluster"
kind delete cluster --name "${CLUSTER}" > /dev/null 2>&1 || true
# --retain: a node that failed stays until its logs are read (cleanup removes it)
# without the thousands of request lines of kubeadm
# shortcut: one retry; kubeadm init of a fresh node fails now and then on the runners, before any code of ours
for try in 1 2; do
  kind create cluster --name "${CLUSTER}" --wait 5m --retain > "${WORK}/kind.log" 2>&1 && break
  # kubeadm is verbose: the reason is at the end, the log of the job gets cut in the middle
  echo "--- kind, last lines"; grep -v round_trippers.go "${WORK}/kind.log" | tail -n 25 | cut -c1-600
  diagnose
  [ "${try}" = 2 ] && exit 1
  echo "cluster creation failed, trying once more"
  kind delete cluster --name "${CLUSTER}" > /dev/null 2>&1 || true
done
if [ "${LXR_KIND_VIA_NODE_IP:-0}" = 1 ]; then
  # this job is a container: join the network of the cluster and use the address of its node
  docker network connect kind "$(hostname)" 2> /dev/null || true
  IP=$(docker inspect -f '{{.NetworkSettings.Networks.kind.IPAddress}}' "${NODE}")
  K config set-cluster "kind-${CLUSTER}" --server="https://${IP}:6443" > /dev/null
fi
kind load docker-image "${IMAGE}" "${CSI_IMAGE}" --name "${CLUSTER}"

echo "volume with the database"
K apply -f - > /dev/null <<EOF
apiVersion: v1
kind: PersistentVolumeClaim
metadata: { name: lxr-repo }
spec:
  accessModes: [ReadWriteOnce]
  resources: { requests: { storage: 1Gi } }
---
apiVersion: v1
kind: Pod
metadata: { name: filler }
spec:
  containers:
    - name: filler
      image: ${IMAGE}
      command: ["sleep", "infinity"]
      volumeMounts: [ { name: repo, mountPath: /repo } ]
  volumes: [ { name: repo, persistentVolumeClaim: { claimName: lxr-repo } } ]
EOF
K wait --for=condition=Ready pod/filler --timeout=180s > /dev/null
K exec -i filler -- tar xzf - -C /repo < "${WORK}/data.tgz"
K delete pod filler --wait=true > /dev/null
K create secret generic lxr-sinks --from-file="${WORK}/sinks.json" > /dev/null
K create secret generic lxr-keys --from-file="${WORK}/keys/reader.asc" --from-file="${WORK}/keys/signer.asc" > /dev/null

echo "pod with the sidecar"
# the manifest of the example, with the images of this test
sed -e "s|ghcr.io/elykseer/elykseer-ml-mount:main|${IMAGE}|" \
    -e "s|debian:trixie-slim|${IMAGE}|" \
    -e "s|value: \"change-me\"|value: kindtest|" \
    -e "s|value: \"change-me-signer\"|value: \"$(cat "${WORK}/signer.fpr")\"|" \
    deploy/sidecar/pod.yaml > "${WORK}/pod.yaml"
K apply -f "${WORK}/pod.yaml" > /dev/null
check "the pod gets ready" K wait --for=condition=Ready "pod/${POD}" --timeout=180s

app() { K exec "${POD}" -c app -- "$@"; }
same_files() { K exec -i "${POD}" -c app -- sh -c 'cd /lxr/data && md5sum -c --quiet -' < "${WORK}/sums"; }
check "the application reads the files" same_files
check "and the symlink" test "$(app readlink /lxr/data/src/link)" = sub/hello
check "it cannot write" test "$(app sh -c 'echo x > /lxr/data/src/empty' 2>&1 | grep -c 'Read-only file system')" -eq 1
check "it is not privileged" app sh -c '! mount -t tmpfs none /mnt 2>/dev/null'

echo "the sidecar is killed"
restarts() { K get pod "${POD}" -o jsonpath='{.status.initContainerStatuses[0].restartCount}'; }
check "kill it" docker exec "${NODE}" sh -c 'pkill -9 -x lxr_mount'
restarted() { for _ in $(seq 90); do [ "$(restarts)" -ge 1 ] && return 0; sleep 1; done; return 1; }
check "it is started again" restarted
check "and gets ready" K wait --for=condition=Ready "pod/${POD}" --timeout=180s
check "the application reads the files again" same_files

echo "the pod is deleted"
check "delete" K delete pod "${POD}" --wait=true --timeout=120s
no_mount() { test "$(docker exec "${NODE}" grep -c ' fuse.lxr ' /proc/mounts)" -eq 0; }
check "no mount is left on the node" no_mount

echo "the sidecar is killed while the pod is deleted"
check "the pod again" K apply -f "${WORK}/pod.yaml"
check "gets ready" K wait --for=condition=Ready "pod/${POD}" --timeout=180s
check "kill the sidecar" docker exec "${NODE}" sh -c 'pkill -9 -x lxr_mount'
check "delete at once" K delete pod "${POD}" --wait=true --timeout=120s
check "no mount is left on the node" no_mount

echo "the plugin (CSI)"
# the database and the chunks on the node, where the plugin reads them; the sinks of the
# plugin are below /repos
REPOS=/srv/lxr
docker exec "${NODE}" mkdir -p "${REPOS}/kindtest"
# only the database and the chunks: the keys come through the secret
docker exec -i "${NODE}" tar xzf - -C "${REPOS}/kindtest" db sink < "${WORK}/data.tgz"
sed -e "s|/repo/sink|/repos/kindtest/sink|" "${WORK}/sinks.json" > "${WORK}/sinks-csi.json"
K create namespace lxr-system > /dev/null
K -n lxr-system create secret generic lxr-keys-kindtest \
  --from-file="${WORK}/keys/reader.asc" --from-file="${WORK}/keys/signer.asc" --from-file=sinks.json="${WORK}/sinks-csi.json" > /dev/null
# the inline volume gets its secret in the namespace of the pod
K create secret generic lxr-keys-kindtest \
  --from-file="${WORK}/keys/reader.asc" --from-file="${WORK}/keys/signer.asc" --from-file=sinks.json="${WORK}/sinks-csi.json" > /dev/null
check "the chart is installed" helm --kube-context "kind-${CLUSTER}" install lxr-csi deploy/csi/chart -n lxr-system \
  --set image.repository=lxr-csi --set image.tag=it --set image.pullPolicy=Never --set repositories.hostPath="${REPOS}" --wait --timeout 3m
plugin_registered() {
  for _ in $(seq 60); do
    K get csinode -o jsonpath='{.items[*].spec.drivers[*].name}' | grep -q lxr.csi.elykseer.org && return 0
    sleep 1
  done
  return 1
}
check "the plugin is registered" plugin_registered

SIGNER=$(cat "${WORK}/signer.fpr")
# a persistent volume (the secret is in the namespace of the plugin) and an inline volume
K apply -f - > /dev/null <<EOF
apiVersion: v1
kind: PersistentVolume
metadata: { name: lxr-kindtest }
spec:
  capacity: { storage: 1Gi }
  accessModes: [ReadOnlyMany]
  persistentVolumeReclaimPolicy: Retain
  storageClassName: ""
  claimRef: { namespace: default, name: lxr-kindtest }
  csi:
    driver: lxr.csi.elykseer.org
    volumeHandle: lxr-kindtest
    readOnly: true
    volumeAttributes: { repository: kindtest/db, identity: kindtest, signer: "${SIGNER}" }
    nodePublishSecretRef: { name: lxr-keys-kindtest, namespace: lxr-system }
---
apiVersion: v1
kind: PersistentVolumeClaim
metadata: { name: lxr-kindtest }
spec:
  accessModes: [ReadOnlyMany]
  storageClassName: ""
  volumeName: lxr-kindtest
  resources: { requests: { storage: 1Gi } }
---
apiVersion: v1
kind: Pod
metadata: { name: csi-inline }
spec:
  containers:
    - name: app
      image: ${IMAGE}
      imagePullPolicy: Never
      command: ["sleep", "infinity"]
      volumeMounts: [ { name: backup, mountPath: /lxr/data, readOnly: true } ]
  volumes:
    - name: backup
      csi:
        driver: lxr.csi.elykseer.org
        readOnly: true
        volumeAttributes: { repository: kindtest/db, identity: kindtest, signer: "${SIGNER}", subPath: src }
        nodePublishSecretRef: { name: lxr-keys-kindtest }
EOF
csi_pod() {   # a pod that is not privileged, with the persistent volume
  K apply -f - > /dev/null <<EOF
apiVersion: v1
kind: Pod
metadata: { name: csi-pv }
spec:
  containers:
    - name: app
      image: ${IMAGE}
      imagePullPolicy: Never
      command: ["sleep", "infinity"]
      volumeMounts: [ { name: backup, mountPath: /lxr/data, readOnly: true } ]
  volumes: [ { name: backup, persistentVolumeClaim: { claimName: lxr-kindtest, readOnly: true } } ]
EOF
}
csi_pod
csi_files() { K exec -i csi-pv -- sh -c 'cd /lxr/data && md5sum -c --quiet -' < "${WORK}/sums"; }
check "pod with the persistent volume gets ready" K wait --for=condition=Ready pod/csi-pv --timeout=180s
check "it reads the files" csi_files
check "and the symlink" test "$(K exec csi-pv -- readlink /lxr/data/src/link)" = sub/hello
check "it cannot write" test "$(K exec csi-pv -- sh -c 'echo x > /lxr/data/src/empty' 2>&1 | grep -c 'Read-only file system')" -eq 1
check "it is not privileged" K exec csi-pv -- sh -c '! mount -t tmpfs none /mnt 2>/dev/null'
check "pod with the inline volume gets ready" K wait --for=condition=Ready pod/csi-inline --timeout=180s
check "it sees the sub path" test "$(K exec csi-inline -- cat /lxr/data/sub/hello)" = hello

echo "the plugin: pods are deleted"
check "delete the pods" K delete pod csi-pv csi-inline --wait=true --timeout=120s
check "no mount is left on the node" no_mount
no_keys() { test "$(K -n lxr-system exec ds/lxr-csi-node -c driver -- sh -c 'ls /run/lxr | wc -l')" -eq 0; }
check "no keys are left in the plugin" no_keys

echo "the plugin: a pod is started again"
csi_pod
check "the pod gets ready" K wait --for=condition=Ready pod/csi-pv --timeout=180s
check "it reads the files" csi_files

echo "the plugin: repositories and policies"
SIGNER=$(cat "${WORK}/signer.fpr")
for ns in team-a team-b team-c; do K create namespace "${ns}" > /dev/null; done
K apply -f - > /dev/null <<EOF
apiVersion: lxr.elykseer.org/v1alpha1
kind: LxrRepository
metadata: { name: kindtest }
spec:
  path: kindtest/db
  identity: kindtest
  signer: "${SIGNER}"
  secretRef: { name: lxr-keys-kindtest }
---
apiVersion: lxr.elykseer.org/v1alpha1
kind: LxrAccessPolicy
metadata: { name: kindtest-team-a }
spec: { repository: kindtest, namespaces: [team-a] }
---
apiVersion: lxr.elykseer.org/v1alpha1
kind: LxrAccessPolicy
metadata: { name: kindtest-team-c }
spec: { repository: kindtest, namespaces: [team-c], subPaths: ["src/sub"] }
EOF
check "the repository is listed" test "$(K get lxrrepositories -o name | wc -l)" -eq 1
# the plugin mirrors the git branches of the repository (every 30 s)
snapshots_listed() {
  for _ in $(seq 1 45); do
    [ "$(K get lxrsnapshots -l lxr.elykseer.org/repository=kindtest -o name | wc -l)" -ge 1 ] && return 0
    sleep 2
  done
  return 1
}
check "the snapshots of the repository are listed" snapshots_listed
check "a snapshot names its repository and time" \
  test -n "$(K get lxrsnapshots -l lxr.elykseer.org/repository=kindtest -o jsonpath='{.items[0].spec.time}')"
# a pod with an inline volume that names the repository: it has no secret
ref_pod() {   # namespace, name, sub path
  K apply -n "$1" -f - > /dev/null <<EOF
apiVersion: v1
kind: Pod
metadata: { name: $2 }
spec:
  containers:
    - name: app
      image: ${IMAGE}
      imagePullPolicy: Never
      command: ["sleep", "infinity"]
      volumeMounts: [ { name: backup, mountPath: /lxr/data, readOnly: true } ]
  volumes:
    - name: backup
      csi:
        driver: lxr.csi.elykseer.org
        readOnly: true
        volumeAttributes: { repositoryRef: kindtest, subPath: "$3" }
EOF
}
denied() {   # namespace, pod: the pod is refused by the plugin, with the reason
  for _ in $(seq 120); do
    K -n "$1" get events --field-selector "involvedObject.name=$2" -o jsonpath='{.items[*].message}' | grep -q "no policy allows namespace '$1'" && return 0
    sleep 1
  done
  return 1
}
ref_pod team-a ref-a ""
ref_pod team-b ref-b ""
ref_pod team-c ref-c-out "src"
ref_pod team-c ref-c-in "src/sub"
check "team-a: the pod gets ready" K -n team-a wait --for=condition=Ready pod/ref-a --timeout=180s
ref_files() { K -n "$1" exec -i "$2" -- sh -c 'cd /lxr/data && md5sum -c --quiet -' < "${WORK}/sums"; }
check "team-a: it reads the files" ref_files team-a ref-a
check "team-b: no policy, the plugin refuses" denied team-b ref-b
check "team-b: the pod is not running" test "$(K -n team-b get pod ref-b -o jsonpath='{.status.phase}')" = Pending
check "team-c: a sub path outside of the policy is refused" denied team-c ref-c-out
check "team-c: a sub path of the policy is mounted" K -n team-c wait --for=condition=Ready pod/ref-c-in --timeout=180s
check "team-c: and shows only that directory" test "$(K -n team-c exec ref-c-in -- cat /lxr/data/hello)" = hello

echo "the plugin: direct volumes are switched off"
check "helm upgrade" helm --kube-context "kind-${CLUSTER}" upgrade lxr-csi deploy/csi/chart -n lxr-system \
  --set image.repository=lxr-csi --set image.tag=it --set image.pullPolicy=Never --set repositories.hostPath="${REPOS}" --set directVolumes=false --wait --timeout 3m
K -n team-a create secret generic lxr-keys-kindtest --from-file="${WORK}/keys/reader.asc" --from-file="${WORK}/keys/signer.asc" > /dev/null
K apply -n team-a -f - > /dev/null <<EOF
apiVersion: v1
kind: Pod
metadata: { name: direct-a }
spec:
  containers:
    - name: app
      image: ${IMAGE}
      imagePullPolicy: Never
      command: ["sleep", "infinity"]
      volumeMounts: [ { name: backup, mountPath: /lxr/data, readOnly: true } ]
  volumes:
    - name: backup
      csi:
        driver: lxr.csi.elykseer.org
        readOnly: true
        volumeAttributes: { repository: kindtest/db, identity: kindtest, signer: "${SIGNER}" }
        nodePublishSecretRef: { name: lxr-keys-kindtest }
EOF
direct_refused() {
  for _ in $(seq 120); do
    K -n team-a get events --field-selector involvedObject.name=direct-a -o jsonpath='{.items[*].message}' | grep -q "directVolumes is off" && return 0
    sleep 1
  done
  return 1
}
check "a volume with direct attributes is refused" direct_refused
# the plugin was started again: the mounts of the pods before it ended (the known limit), a new pod mounts
ref_pod team-a ref-a2 ""
check "but a named repository still works for team-a" K -n team-a wait --for=condition=Ready pod/ref-a2 --timeout=180s
check "and reads the files" ref_files team-a ref-a2

echo "the plugin: dynamic provisioning"
K apply -f - > /dev/null <<EOF
apiVersion: storage.k8s.io/v1
kind: StorageClass
metadata: { name: lxr-sub }
provisioner: lxr.csi.elykseer.org
parameters: { repositoryRef: kindtest, subPath: "src/sub" }
---
apiVersion: storage.k8s.io/v1
kind: StorageClass
metadata: { name: lxr-none }
provisioner: lxr.csi.elykseer.org
parameters: { repositoryRef: does-not-exist }
EOF
for c in sub none; do
K apply -n team-c -f - > /dev/null <<EOF
apiVersion: v1
kind: PersistentVolumeClaim
metadata: { name: claim-$c }
spec:
  accessModes: [ReadOnlyMany]
  storageClassName: lxr-$c
  resources: { requests: { storage: 1Mi } }
EOF
done
K apply -n team-c -f - > /dev/null <<EOF
apiVersion: v1
kind: Pod
metadata: { name: claim-pod }
spec:
  containers:
    - name: app
      image: ${IMAGE}
      imagePullPolicy: Never
      command: ["sleep", "infinity"]
      volumeMounts: [ { name: backup, mountPath: /lxr/data, readOnly: true } ]
  volumes:
    - name: backup
      persistentVolumeClaim: { claimName: claim-sub, readOnly: true }
EOF
check "a claim of the class gets a volume and the pod mounts it" K -n team-c wait --for=condition=Ready pod/claim-pod --timeout=240s
check "it shows the sub path of the class" test "$(K -n team-c exec claim-pod -- cat /lxr/data/hello)" = hello
claim_failed() {
  for _ in $(seq 90); do
    K -n team-c get events --field-selector involvedObject.name=claim-none -o jsonpath='{.items[*].reason}' | grep -q ProvisioningFailed && return 0
    sleep 1
  done
  return 1
}
check "a class of a repository that does not exist: no volume" claim_failed
check "and the claim stays pending" test "$(K -n team-c get pvc claim-none -o jsonpath='{.status.phase}')" = Pending

if [ "${NFAIL}" -gt 0 ]; then
  echo "${NFAIL} Kubernetes test(s) failed"
  exit 1
fi
echo "all Kubernetes tests passed"
