type t =
  | Title of
      { title : string
      ; timestamp : string
      ; version : string
      ; doc_id : string
      }
  | Commentary of { text : string }
  | Code of
      { lang : string
      ; code : string
      ; is_image : bool
      }
  | Output of { content : string }
  | Image_output of
      { alt_text : string
      ; filename : string
      }
