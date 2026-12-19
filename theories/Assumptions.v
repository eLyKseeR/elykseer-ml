(**
      e L y K s e e R
*)

(**
 Module: Assumptions
 Description: reports the trust base of the specification.

 For every proved statement and for the entry points that get extracted to
 OCaml, `Print Assumptions` lists the axioms and parameters they depend on
 (FFI shims, unproved specifications, Admitted lemmas).

 The output is compared against the committed allowlist
 `theories/Assumptions.expected` by `theories/assumptions.sh check`, which also
 runs in CI. A new axiom therefore shows up as a diff in review.

 To accept a change on purpose: `theories/assumptions.sh update` and commit the result.
 *)

From LXR Require Import Assembly AssemblyCache CheckApos Distribution DistributionReplicas Environment Nchunks Processor Paths SinkRules KeyringRules Relchunks Reader Policy Listing.

(** * Proved statements

    These should ideally be closed under the global context. *)

Locate CheckApos.CheckApos.idx2apos32_closed_form_equiv.
Print Assumptions CheckApos.CheckApos.idx2apos32_closed_form_equiv.
Locate CheckApos.CheckApos.idx2apos32_injective.
Print Assumptions CheckApos.CheckApos.idx2apos32_injective.
Locate CheckApos.CheckApos.idx2apos32_lower_bound.
Print Assumptions CheckApos.CheckApos.idx2apos32_lower_bound.
Locate CheckApos.CheckApos.idx2apos32_upper_bound.
Print Assumptions CheckApos.CheckApos.idx2apos32_upper_bound.
Locate CheckApos.CheckApos.idx2apos32_fits_32bit.
Print Assumptions CheckApos.CheckApos.idx2apos32_fits_32bit.
Locate CheckApos.CheckApos.nchunks_idempotent.
Print Assumptions CheckApos.CheckApos.nchunks_idempotent.
Locate CheckApos.CheckApos.step_spec.
Print Assumptions CheckApos.CheckApos.step_spec.
Locate CheckApos.CheckApos.iter_step.
Print Assumptions CheckApos.CheckApos.iter_step.
Locate CheckApos.CheckApos.incremental_eq_stripe.
Print Assumptions CheckApos.CheckApos.incremental_eq_stripe.
Locate CheckApos.CheckApos.stripe_range.
Print Assumptions CheckApos.CheckApos.stripe_range.
Locate CheckApos.CheckApos.unstripe_range.
Print Assumptions CheckApos.CheckApos.unstripe_range.
Locate CheckApos.CheckApos.unstripe_stripe.
Print Assumptions CheckApos.CheckApos.unstripe_stripe.
Locate CheckApos.CheckApos.stripe_unstripe.
Print Assumptions CheckApos.CheckApos.stripe_unstripe.
Locate CheckApos.CheckApos.stripe_injective.
Print Assumptions CheckApos.CheckApos.stripe_injective.
Locate AssemblyCache.emptyread_id.
Print Assumptions AssemblyCache.emptyread_id.
Locate AssemblyCache.run_read_requests_unreadable.
Print Assumptions AssemblyCache.run_read_requests_unreadable.
Locate AssemblyCache.emptywrite_id.
Print Assumptions AssemblyCache.emptywrite_id.
Locate AssemblyCache.writable_emptywrite_id.
Print Assumptions AssemblyCache.writable_emptywrite_id.
Locate AssemblyCache.readonly_refuses_write.
Print Assumptions AssemblyCache.readonly_refuses_write.
Locate Distribution.plan_covers.
Print Assumptions Distribution.plan_covers.
Locate Distribution.assign_each_once.
Print Assumptions Distribution.assign_each_once.
Locate Distribution.assign_only_holders.
Print Assumptions Distribution.assign_only_holders.
Locate Distribution.assign_covers.
Print Assumptions Distribution.assign_covers.
Locate Distribution.assign_breaker.
Print Assumptions Distribution.assign_breaker.
Locate Distribution.fetch_complete.
Print Assumptions Distribution.fetch_complete.
Locate Distribution.get_chunks_verified.
Print Assumptions Distribution.get_chunks_verified.
Locate Distribution.get_chunks_complete.
Print Assumptions Distribution.get_chunks_complete.
Locate Distribution.get_verified_ok.
Print Assumptions Distribution.get_verified_ok.
Locate Distribution.local_ready_chunk.
Print Assumptions Distribution.local_ready_chunk.
Locate Distribution.run_all_result_each.
Print Assumptions Distribution.run_all_result_each.
Locate Distribution.run_all_covers.
Print Assumptions Distribution.run_all_covers.
Locate Distribution.run_all_ok_was_copied.
Print Assumptions Distribution.run_all_ok_was_copied.
Locate Distribution.repair_needs_local.
Print Assumptions Distribution.repair_needs_local.
Locate Distribution.repair_ok.
Print Assumptions Distribution.repair_ok.
Locate Distribution.probe_tagged_healthy.
Print Assumptions Distribution.probe_tagged_healthy.
Locate Distribution.put_tagged_ok.
Print Assumptions Distribution.put_tagged_ok.
Locate Distribution.new_challenges_fresh.
Print Assumptions Distribution.new_challenges_fresh.
Locate Distribution.challenge_healthy.
Print Assumptions Distribution.challenge_healthy.
Locate Distribution.backup_other.
Print Assumptions Distribution.backup_other.
Locate Distribution.p95_measured.
Print Assumptions Distribution.p95_measured.
Locate Distribution.observe_recent_bounded.
Print Assumptions Distribution.observe_recent_bounded.
Locate Distribution.run_ok_was_copied.
Print Assumptions Distribution.run_ok_was_copied.
Locate Distribution.FSSink.put_copied_is_chunk.
Print Assumptions Distribution.FSSink.put_copied_is_chunk.
Locate Distribution.FSSink.put_present_is_chunk.
Print Assumptions Distribution.FSSink.put_present_is_chunk.
Locate Distribution.holders_have_chunk.
Print Assumptions Distribution.holders_have_chunk.
Locate Distribution.probe_healthy.
Print Assumptions Distribution.probe_healthy.
Locate Distribution.probe_damaged.
Print Assumptions Distribution.probe_damaged.
Locate Distribution.not_at_risk_healthy.
Print Assumptions Distribution.not_at_risk_healthy.
Locate Distribution.at_risk_not_healthy.
Print Assumptions Distribution.at_risk_not_healthy.
Locate Distribution.select_each_once.
Print Assumptions Distribution.select_each_once.
Locate Distribution.select_reads_hashed.
Print Assumptions Distribution.select_reads_hashed.
Locate Distribution.select_damaged_full.
Print Assumptions Distribution.select_damaged_full.
Locate Distribution.select_all_full.
Print Assumptions Distribution.select_all_full.
Locate DistributionReplicas.copies_exact.
Print Assumptions DistributionReplicas.copies_exact.
Locate DistributionReplicas.plan_replicas.
Print Assumptions DistributionReplicas.plan_replicas.
Locate Distribution.ok_plan_complete.
Print Assumptions Distribution.ok_plan_complete.
Locate Distribution.attempts_bounded.
Print Assumptions Distribution.attempts_bounded.
Locate Distribution.deadline_respected.
Print Assumptions Distribution.deadline_respected.
Locate Distribution.tried_at_least_once.
Print Assumptions Distribution.tried_at_least_once.
Locate Distribution.ok_was_copied.
Print Assumptions Distribution.ok_was_copied.
Locate Distribution.restore_ok_complete.
Print Assumptions Distribution.restore_ok_complete.
Locate Distribution.FSSink.get_copied_size.
Print Assumptions Distribution.FSSink.get_copied_size.
Locate Distribution.S3Sink.get_copied_size.
Print Assumptions Distribution.S3Sink.get_copied_size.
Locate Distribution.S3Sink.remove_ok.
Print Assumptions Distribution.S3Sink.remove_ok.

(** * Extracted entry points

    Their assumptions are the FFI shims the OCaml/C++ side has to honour. *)

Locate Nchunks.from_positive.
Print Assumptions Nchunks.from_positive.
Locate Assembly.backup.
Print Assumptions Assembly.backup.
Locate Assembly.finish.
Print Assumptions Assembly.finish.
Locate Assembly.encrypt.
Print Assumptions Assembly.encrypt.
Locate Assembly.decrypt.
Print Assumptions Assembly.decrypt.
Locate Assembly.recall.
Print Assumptions Assembly.recall.
Locate Assembly.restore.
Print Assumptions Assembly.restore.
Locate Assembly.extract.
Print Assumptions Assembly.extract.
Locate EnvironmentWritable.backup.
Print Assumptions EnvironmentWritable.backup.
Locate EnvironmentReadable.restore_assembly.
Print Assumptions EnvironmentReadable.restore_assembly.
Locate Processor.prepare_processor.
Print Assumptions Processor.prepare_processor.
Locate Processor.file_backup.
Print Assumptions Processor.file_backup.
Locate Processor.file_restore.
Print Assumptions Processor.file_restore.
Locate Processor.list_directory_entries.
Print Assumptions Processor.list_directory_entries.
Locate Processor.close.
Print Assumptions Processor.close.
Locate Distribution.run.
Print Assumptions Distribution.run.
Locate Distribution.get_chunks.
Print Assumptions Distribution.get_chunks.
Locate Distribution.local_chunk.
Print Assumptions Distribution.local_chunk.
Locate Distribution.repair.
Print Assumptions Distribution.repair.
Locate Distribution.sink_remove.
Print Assumptions Distribution.sink_remove.
Locate Distribution.sink_size.
Print Assumptions Distribution.sink_size.
Locate Distribution.sink_hash_range.
Print Assumptions Distribution.sink_hash_range.
Locate Distribution.chunk_tag_key.
Print Assumptions Distribution.chunk_tag_key.
Locate Distribution.get_tags.
Print Assumptions Distribution.get_tags.
Locate Distribution.probe.
Print Assumptions Distribution.probe.

(** * Rules moved from OCaml (Paths, SinkRules, KeyringRules, consolidate_files, S3 region) *)

Locate Paths.split_join.
Print Assumptions Paths.split_join.
Locate Paths.split_no_slash.
Print Assumptions Paths.split_no_slash.
Locate Paths.split_join_components.
Print Assumptions Paths.split_join_components.
Locate Paths.restore_relpath_no_dotdot.
Print Assumptions Paths.restore_relpath_no_dotdot.
Locate Paths.restore_relpath_idempotent.
Print Assumptions Paths.restore_relpath_idempotent.
Locate Paths.restore_relpath_relative.
Print Assumptions Paths.restore_relpath_relative.
Locate Paths.is_below_refl.
Print Assumptions Paths.is_below_refl.
Locate Paths.is_below_trans.
Print Assumptions Paths.is_below_trans.
Locate Paths.is_below_boundary.
Print Assumptions Paths.is_below_boundary.
Locate Paths.split_dir_join.
Print Assumptions Paths.split_dir_join.
Locate SinkRules.check_protocol_secure.
Print Assumptions SinkRules.check_protocol_secure.
Locate SinkRules.check_protocol_no_clear.
Print Assumptions SinkRules.check_protocol_no_clear.
Locate SinkRules.valid_path_safe.
Print Assumptions SinkRules.valid_path_safe.
Locate SinkRules.valid_remote_safe.
Print Assumptions SinkRules.valid_remote_safe.
Locate SinkRules.valid_host_safe.
Print Assumptions SinkRules.valid_host_safe.
Locate SinkRules.valid_port_digits.
Print Assumptions SinkRules.valid_port_digits.
Locate SinkRules.valid_prefix_ascii.
Print Assumptions SinkRules.valid_prefix_ascii.
Locate SinkRules.resolve_secret_env_wins.
Print Assumptions SinkRules.resolve_secret_env_wins.
Locate SinkRules.inline_secret_resolved.
Print Assumptions SinkRules.inline_secret_resolved.
Locate SinkRules.config_mode_refuses.
Print Assumptions SinkRules.config_mode_refuses.
Locate SinkRules.with_retry_bounded.
Print Assumptions SinkRules.with_retry_bounded.
Locate SinkRules.unique_names_nodup.
Print Assumptions SinkRules.unique_names_nodup.
Locate SinkRules.unique_names_keeps.
Print Assumptions SinkRules.unique_names_keeps.
Locate KeyringRules.fingerprint_spec.
Print Assumptions KeyringRules.fingerprint_spec.
Locate KeyringRules.fingerprint_idempotent.
Print Assumptions KeyringRules.fingerprint_idempotent.
Locate KeyringRules.sort_uniq_sorted.
Print Assumptions KeyringRules.sort_uniq_sorted.
Locate KeyringRules.sort_uniq_in.
Print Assumptions KeyringRules.sort_uniq_in.
Locate KeyringRules.recipient_list_ok.
Print Assumptions KeyringRules.recipient_list_ok.
Locate KeyringRules.check_payload_ok.
Print Assumptions KeyringRules.check_payload_ok.
Locate KeyringRules.load_keyring_signed.
Print Assumptions KeyringRules.load_keyring_signed.
Locate Environment.consolidate_files_blocks.
Print Assumptions Environment.consolidate_files_blocks.
Locate Environment.number_down_ids.
Print Assumptions Environment.number_down_ids.
Locate Distribution.extract_s3_region_label.
Print Assumptions Distribution.extract_s3_region_label.

(** * Rules moved from OCaml (Relchunks, Reader) *)

Locate RelchunksRules.merge_chunk_conflict.
Print Assumptions RelchunksRules.merge_chunk_conflict.
Locate RelchunksRules.merge_chunk_first.
Print Assumptions RelchunksRules.merge_chunk_first.
Locate RelchunksRules.merge_chunk_copies.
Print Assumptions RelchunksRules.merge_chunk_copies.
Locate RelchunksRules.sort_cid_perm.
Print Assumptions RelchunksRules.sort_cid_perm.
Locate RelchunksRules.sort_cid_sorted.
Print Assumptions RelchunksRules.sort_cid_sorted.
Locate RelchunksRules.merge_sorted.
Print Assumptions RelchunksRules.merge_sorted.
Locate RelchunksRules.merge_keys_nodup.
Print Assumptions RelchunksRules.merge_keys_nodup.
Locate RelchunksRules.merge_conflicts.
Print Assumptions RelchunksRules.merge_conflicts.
Locate RelchunksRules.merge_idempotent.
Print Assumptions RelchunksRules.merge_idempotent.
Locate RelchunksRules.merge_keeps_sinks_old.
Print Assumptions RelchunksRules.merge_keeps_sinks_old.
Locate RelchunksRules.merge_keeps_sinks_fresh.
Print Assumptions RelchunksRules.merge_keeps_sinks_fresh.
Locate RelchunksRules.take_challenge_spec.
Print Assumptions RelchunksRules.take_challenge_spec.
Locate RelchunksRules.take_challenge_was_unused.
Print Assumptions RelchunksRules.take_challenge_was_unused.
Locate RelchunksRules.extend_challenges_last.
Print Assumptions RelchunksRules.extend_challenges_last.
Locate RelchunksRules.sinks_of_spec.
Print Assumptions RelchunksRules.sinks_of_spec.
Locate ReaderRules.covers_total.
Print Assumptions ReaderRules.covers_total.
Locate ReaderRules.read_len_spec.
Print Assumptions ReaderRules.read_len_spec.
Locate ReaderRules.plan_ok.
Print Assumptions ReaderRules.plan_ok.
Locate ReaderRules.plan_is_slice.
Print Assumptions ReaderRules.plan_is_slice.
Locate ReaderRules.search_spec.
Print Assumptions ReaderRules.search_spec.

(** * Access policy of the CSI plugin (Policy) *)

Locate PolicyRules.clean_stack_good.
Print Assumptions PolicyRules.clean_stack_good.
Locate PolicyRules.clean_sub_no_dotdot.
Print Assumptions PolicyRules.clean_sub_no_dotdot.
Locate PolicyRules.clean_sub_idempotent.
Print Assumptions PolicyRules.clean_sub_idempotent.
Locate PolicyRules.default_deny.
Print Assumptions PolicyRules.default_deny.
Locate PolicyRules.allowed_monotone.
Print Assumptions PolicyRules.allowed_monotone.
Locate PolicyRules.allowed_from_policy.
Print Assumptions PolicyRules.allowed_from_policy.
Locate PolicyRules.other_repository_grants_nothing.
Print Assumptions PolicyRules.other_repository_grants_nothing.
Locate PolicyRules.invalid_policy_grants_nothing.
Print Assumptions PolicyRules.invalid_policy_grants_nothing.
Locate PolicyRules.subpath_below_granted.
Print Assumptions PolicyRules.subpath_below_granted.

(** * Directory listings (Listing) *)

Locate ListingRules.decide_seen.
Print Assumptions ListingRules.decide_seen.
Locate ListingRules.decide_keep.
Print Assumptions ListingRules.decide_keep.
Locate ListingRules.decide_walked_unseen.
Print Assumptions ListingRules.decide_walked_unseen.
Locate ListingRules.decide_walked_keep_other.
Print Assumptions ListingRules.decide_walked_keep_other.
Locate ListingRules.decide_walked_keep_new.
Print Assumptions ListingRules.decide_walked_keep_new.
Locate ListingRules.decide_unwalked_unseen.
Print Assumptions ListingRules.decide_unwalked_unseen.
Locate ListingRules.decide_unwalked_keep.
Print Assumptions ListingRules.decide_unwalked_keep.
Locate ListingRules.decide_from.
Print Assumptions ListingRules.decide_from.
Locate ListingRules.dir_gone_spec.
Print Assumptions ListingRules.dir_gone_spec.
Locate ListingRules.plan_damaged_not_overwritten.
Print Assumptions ListingRules.plan_damaged_not_overwritten.
Locate ListingRules.plan_refuse_only_damaged.
Print Assumptions ListingRules.plan_refuse_only_damaged.
Locate ListingRules.plan_unchanged_no_write.
Print Assumptions ListingRules.plan_unchanged_no_write.
Locate ListingRules.plan_changed_write.
Print Assumptions ListingRules.plan_changed_write.
Locate ListingRules.plan_repair_writes.
Print Assumptions ListingRules.plan_repair_writes.
