open Lwt_react

let add_index e = 
  e |> E.fold (fun acc v -> match acc with
    | None -> Some (0, v)
    | Some (i, _) -> Some (succ i, v)
  ) None
  |> E.fmap CCFun.id

let limit n e =
  add_index e
  |> E.fmap (fun (i, v) ->
    if i < n then Some v else None
  )

let reccur ~at init e = S.hold init e |> Signal.sample ~at

let bind ~init f e = e |> E.map f |> E.switch init

let never () = E.create () |> fst

let downsample ~to_ ~zero ~add input_e =
  let accumulate_between_frames
      (acc_v, prev_was_frame, frame, last_frame, frame_of_last_value)
    = function
      | `Frame f ->
        acc_v, true, Some f, frame, frame_of_last_value
      | `Value v ->
        let acc_v = if prev_was_frame then zero else acc_v in
        add acc_v v, false, frame, last_frame, frame
      | `FrameValue (f, v) ->
        let acc_v = if prev_was_frame then zero else acc_v in
        add acc_v v, true, Some f, frame, frame
  in
  let merge acc e = 
    match acc, e with
    | None, e -> Some e
    | Some (`Frame f), `Value v 
    | Some (`Value v), `Frame f -> Some (`FrameValue (f, v))
    | _ -> acc
  in
  E.merge merge None [ 
    to_ |> E.map (fun f -> `Frame f);
    input_e |> E.map (fun v -> `Value v);
  ]
  |> E.fmap CCFun.id
  |> E.fold accumulate_between_frames (zero, true, None, None, None)
  |> E.fmap (
    fun (input_v, is_frame, frame, last_frame, frame_of_last_value) ->
      if is_frame &&
         CCOption.equal CCInt.equal
           last_frame
           frame_of_last_value
      then Some input_v
      else None
  )

(**A delayed single event, to allow mapping to signal to pick up the event*)
let create_instant ~sleep =
  let open Lwt.Infix in
  let e, u = E.create () in
  (*> goto maybe this sleep time should be much shorter
      .. some programs might depend on this being more "instant" *)
  Lwt.async (fun () -> sleep 0.01 >|= fun () -> u ());
  e

(*> @note: this is based on Lwt_react.E.fold_s
  * @semantics: events that come in while another is processed are ignored
    * @why;
      * avoids infinite buildup of events in queue when fold-function is slow
      * some input-events carry all the data needed to handle them correctly
        * i.e. not needing handling of all the intermediary events
      * if user builds this semantics on the FRP side, it becomes much more complex
        * .. as Lwt_react just queues up events into the future - so 'instant' React semantics is lost
          * so implementation needs a recursive relationship (e.g. via 'fix') between output of fold_s
            * .. and the event going into fold_s
              * as "when fold_s is done processing input-event" matters for pre-filtering input-events
*)
let fold_s_lossy f acc e =
  let open Lwt.Syntax in
  let acc = ref acc in
  let out_e, out_eupd = E.create () in
  let in_mvar = Lwt_mvar.create_empty () in
  let mutex = Lwt_mutex.create () in
  let iter = e |> E.fmap
      (fun x ->
          Lwt.on_success (
            (*> @note: overwriting queued event for later processing instantly
                .. but in sequence defined by input-event*)
            let _ = Lwt_mvar.take_available in_mvar in
            let* () = Lwt_mvar.put in_mvar x in
            (*> @note: this is implicitly a queue of waiters where 'f' runs in sequence in the future*)
            Lwt_mutex.with_lock mutex (fun () ->
              match Lwt_mvar.take_available in_mvar with
              (*> @note: we ignore queued calls to 'f' if there is no unhandled queued 'x'*)
              | None -> Lwt.return None
              | Some x_queued ->
                let+ x = f !acc x_queued in
                Some x
            )
          ) (function 
            | None -> ()
            (*> @note: we only update output-event when acc is actually updated*)
            | Some x -> acc := x; out_eupd x
          );
          None
      )
  in
  E.select [iter; out_e]





