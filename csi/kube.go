package main

import (
	"bytes"
	"crypto/tls"
	"crypto/x509"
	"encoding/base64"
	"encoding/json"
	"fmt"
	"io"
	"net/http"
	"net/url"
	"os"
	"strings"
	"time"
)

const (
	saDir     = "/var/run/secrets/kubernetes.io/serviceaccount"
	apiGroup  = "/apis/lxr.elykseer.org/v1alpha1"
	maxAnswer = 4 << 20
)

// kube: the few reads of the plugin, with the token of its service account.
// shortcut: no cache and no watch: every publish asks; a node publishes a few volumes a minute.
type kube struct {
	base      string
	namespace string
	token     func() (string, error) // the token is renewed by the kubelet
	client    *http.Client
}

func inCluster() (*kube, error) {
	host, port := os.Getenv("KUBERNETES_SERVICE_HOST"), os.Getenv("KUBERNETES_SERVICE_PORT")
	if host == "" || port == "" {
		return nil, fmt.Errorf("not in a cluster")
	}
	ca, err := os.ReadFile(saDir + "/ca.crt")
	if err != nil {
		return nil, err
	}
	pool := x509.NewCertPool()
	pool.AppendCertsFromPEM(ca)
	ns, err := os.ReadFile(saDir + "/namespace")
	if err != nil {
		return nil, err
	}
	return &kube{
		base:      "https://" + host + ":" + port,
		namespace: strings.TrimSpace(string(ns)),
		token: func() (string, error) {
			b, err := os.ReadFile(saDir + "/token")
			return strings.TrimSpace(string(b)), err
		},
		client: &http.Client{Timeout: 10 * time.Second, Transport: &http.Transport{TLSClientConfig: &tls.Config{RootCAs: pool, MinVersion: tls.VersionTLS12}}},
	}, nil
}

func (k *kube) get(p string, out any) error { return k.send(http.MethodGet, p, nil, out) }

func (k *kube) send(method, p string, in any, out any) error {
	var rd io.Reader
	if in != nil {
		b, err := json.Marshal(in)
		if err != nil {
			return err
		}
		rd = bytes.NewReader(b)
	}
	req, err := http.NewRequest(method, k.base+p, rd)
	if err != nil {
		return err
	}
	if in != nil {
		req.Header.Set("Content-Type", "application/json")
	}
	t, err := k.token()
	if err != nil {
		return err
	}
	req.Header.Set("Authorization", "Bearer "+t)
	req.Header.Set("Accept", "application/json")
	resp, err := k.client.Do(req)
	if err != nil {
		return err
	}
	defer resp.Body.Close()
	body, err := io.ReadAll(io.LimitReader(resp.Body, maxAnswer))
	if err != nil {
		return err
	}
	if resp.StatusCode/100 != 2 {
		return fmt.Errorf("%s: %s", resp.Status, strings.TrimSpace(string(body[:min(len(body), 200)])))
	}
	if out == nil {
		return nil
	}
	return json.Unmarshal(body, out)
}

func (k *kube) Repository(name string) (repositoryObj, error) {
	var r repositoryObj
	if !reName.MatchString(name) {
		return r, fmt.Errorf("not a name")
	}
	return r, k.get(apiGroup+"/lxrrepositories/"+url.PathEscape(name), &r)
}

func (k *kube) Policies() ([]policyObj, error) {
	var l struct {
		Items []policyObj `json:"items"`
	}
	return l.Items, k.get(apiGroup+"/lxraccesspolicies", &l)
}

func (k *kube) Secret(name string) (map[string]string, error) {
	if !reName.MatchString(name) {
		return nil, fmt.Errorf("not a name")
	}
	var s struct {
		Data map[string]string `json:"data"` // base64
	}
	if err := k.get("/api/v1/namespaces/"+url.PathEscape(k.namespace)+"/secrets/"+url.PathEscape(name), &s); err != nil {
		return nil, err
	}
	out := map[string]string{}
	for key, v := range s.Data {
		b, err := base64.StdEncoding.DecodeString(v)
		if err != nil {
			return nil, fmt.Errorf("key '%s' of the secret: %v", key, err)
		}
		out[key] = string(b)
	}
	return out, nil
}
