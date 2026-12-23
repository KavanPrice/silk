type suback_reason_code =
  | Granted_qos0
  | Granted_qos1
  | Granted_qos2
  | Not_authorized
  | Topic_filter_invalid
  | Subscription_ids_not_supported
  | Unspecified_failure

type unsuback_reason_code =
  | Success
  | No_subscription_found
  | Unspecified_failure

type connect_will = {
  topic : string;
  message : string;
  qos : Flags.qos;
  retain : bool;
  properties : Properties.t;
}

type connect_payload = {
  client_id : string;
  will : connect_will option;
  username : string option;
  password : string option;
}

type payload =
  | Connect_payload of connect_payload
  | Publish_payload of string option
  | Subscribe_payload of (string * Flags.subscribe_options) list
  | Suback_payload of suback_reason_code list
  | Unsubscribe_payload of string list
  | Unsuback_payload of unsuback_reason_code list
  | No_payload
