---
layout: post
title: Custom Agentic Harness - Part I
published: false
---

A series devoted to the implementation of a custom Agentic Harness.

The experimental harness will be based on research papers but the code will be developed from first
principles. The goal is to explore context length, tools calls an coding agents. The Terminal Usser Interface
will be the _CLI_.

I will use local LLMs as many capable LLMs are being released at this stage.

My first implementation is based on 

![image-title-here](../images/mem0.png){:width="40%"}{:class="img-responsive"}

I envisage several focussed articles in this series as the field is growing rapidly. But a fully functional
agentic harness will he hard to build as I need to figure out how to create useful workflows. It seems somewhat
daunting now. But there are precursors like the **DeepSeek** harness.

# Access the embedding model

The code hown below accesses _nomic_embed_text_ the embedding model that *Ollama* pulled. The embeddings
are a float vectors.

{% highlight ocaml %}

open Core
open Cohttp
open Cohttp_eio
open Yojson


let embed model_text model = `Assoc [ ("model", `String model);
                                      ( "input", `String model_text ) ]

let get_embedding vectors=
     List.iter vectors ~f:(fun  value ->
                         printf "Embeddings  %f\n"  value)
     (* Yojson.Safe.from_string {|{"embeddings": [1., 1.]}|}; *)
     (* Yojson.Safe.Util.(json |> member "embeddings" |> to_list) *)


let do_post ~sw client uri =
  (* Printf.printf "%s" (Basic.to_string (embed "Test" "nomic-embed-text" )); *)

  let body = Cohttp_eio.Body.of_string (Basic.to_string (embed "Test" "nomic-embed-text" )) in
  Cohttp_eio.Client.post ~sw client ~body uri

let extract_json string_body =
  let embedding_response =     (*  TODO Redendent conversion*)
    string_body
    |> Yojson.Safe.from_string  (* Function calls for reference *)
    (* |> Yojson.Safe.Util.to_assoc *)
    (* |> (fun assoc -> List.Assoc.find_exn assoc "embeddings" ~equal:String.equal) *)
    (* |> Yojson.Safe.Util.to_string *)

  in
  let open Yojson.Safe.Util in
  let l = embedding_response |> member "embeddings" |>  to_list |> List.hd in
  get_embedding (
  match l with
  | Some v ->
               v |> to_list |> List.map ~f:to_float
  | None -> failwith "No embeddings"
  )
(* Make a get call and return the body parsed as json.
 * You could use ppx_deriving_yojson
 *
 *)
let json_body uri ~sw client =
   Client.get ~sw client (Uri.of_string "http://localhost:11434/api/embed")
   |>  fun (_resp, body) ->
  (* here you could check the headers or the response status
   * and deal with errors, see the example on cohttp repo README *)
  Eio.Buf_read.(parse_exn take_all) body ~max_size:2046
  |>  Yojson.Basic.from_string


let api_call () =
  Eio_main.run @@ fun env ->
  let client = Client.make ~https:None env#net in
  Eio.Switch.run @@ fun sw ->
  let resp, body = do_post ~sw client (Uri.of_string "http://127.0.0.1:11434/api/embed") in
  if Http.Status.compare resp.status `OK = 0 then
    let  string_body =  Eio.Buf_read.(parse_exn take_all) body ~max_size:1_000_000 in
    (* let () = print_string  string_body in *)

    extract_json string_body
  else Fmt.epr "Unexpected HTTP status: %a" Http.Status.pp resp.status


{% endhighlight %}
