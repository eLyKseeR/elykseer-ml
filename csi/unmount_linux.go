package main

import (
	"errors"

	"golang.org/x/sys/unix"
)

// unmount detaches at once: a file that is still open does not hold the mount point back
func unmount(target string) error {
	err := unix.Unmount(target, unix.MNT_DETACH)
	if errors.Is(err, unix.EINVAL) || errors.Is(err, unix.ENOENT) { // not mounted
		return nil
	}
	return err
}
