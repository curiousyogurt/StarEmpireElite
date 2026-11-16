(ns com.star-empire-elite.middleware
  (:require [com.biffweb :as biff]
            [com.biffweb.ring :as biff.ring]
            [muuntaja.middleware :as muuntaja]
            [ring.middleware.anti-forgery :as csrf]
            [ring.middleware.defaults :as rd]
            [xtdb.api :as xt]))

(defn wrap-redirect-signed-in [handler]
  (fn [{:keys [session biff/db] :as ctx}]
    ;; Only treat the session as valid if the user entity still exists in the DB.
    ;; After a DB wipe the cookie UID is stale — clear it so the sign-in page works.
    (if (and (some? (:uid session))
             (some? (xt/entity db (:uid session))))
      {:status 303
       :headers {"location" "/app"}}
      (handler (update ctx :session dissoc :uid)))))

(defn wrap-signed-in [handler]
  (fn [{:keys [session biff/db] :as ctx}]
    ;; Verify the user entity exists, not just that the cookie has a UID.
    ;; A stale UID (e.g. after a DB reset) would cause nil user lookups downstream.
    (if (and (some? (:uid session))
             (some? (xt/entity db (:uid session))))
      (handler ctx)
      {:status 303
       :headers {"location" "/signin?error=not-signed-in"}
       :session (dissoc session :uid)})))

;; Stick this function somewhere in your middleware stack below if you want to
;; inspect what things look like before/after certain middleware fns run.
(defn wrap-debug [handler]
  (fn [ctx]
    (let [response (handler ctx)]
      (println "REQUEST")
      (biff/pprint ctx)
      (def ctx* ctx)
      (println "RESPONSE")
      (biff/pprint response)
      (def response* response)
      response)))

;; biff.ring's middleware reads :biff.ring/* keys instead of :biff.middleware/*. Bridge the ones
;; we actually use here so we don't have to touch config.edn or system startup -- :biff/secret is
;; a stable function reference (not request-dependent like :biff/db), so computing this fresh on
;; every request costs nothing and avoids any startup-ordering concerns.
(defn- wrap-biff-ring-compat [handler]
  (fn [{:keys [biff/secret] :biff.middleware/keys [secure on-error] :as ctx}]
    (handler (assoc ctx
                     :biff.ring/cookie-secret (when secret (secret :biff.middleware/cookie-secret))
                     :biff.ring/secure (if (some? secure) secure true)
                     :biff.ring/on-error on-error))))

(defn wrap-site-defaults [handler]
  (-> handler
      biff/wrap-render-rum
      biff/wrap-anti-forgery-websockets
      ;; csrf/wrap-anti-forgery (token-based) is kept, not replaced -- Biff 1's own built-in
      ;; authentication-module (com.biffweb.impl.auth/new-link, used for magic-link signin via
      ;; :biff.auth/check-state, which this app leaves at its default true) reads
      ;; :anti-forgery-token off the request map, a key only this middleware sets. Confirmed by
      ;; testing: removing it crashes /auth/send-link with an NPE inside Biff 1's own auth code,
      ;; not anything app-specific. wrap-csrf-protection below is an *additional* layer (a
      ;; different, Sec-Fetch-Site/Origin-based check), not a swap.
      csrf/wrap-anti-forgery
      biff.ring/wrap-csrf-protection
      biff.ring/wrap-session
      muuntaja/wrap-params
      muuntaja/wrap-format
      (rd/wrap-defaults (-> rd/site-defaults
                            (assoc-in [:security :anti-forgery] false)
                            (assoc-in [:responses :absolute-redirects] true)
                            (assoc :session false)
                            (assoc :static false)))))

(defn wrap-api-defaults [handler]
  (-> handler
      muuntaja/wrap-params
      muuntaja/wrap-format
      (rd/wrap-defaults rd/api-defaults)))

(defn wrap-base-defaults [handler]
  (-> handler
      ;; biff.ring has no replacement for this: it unconditionally forces :scheme :https behind
      ;; the reverse proxy. The app's nginx config sets Host but never X-Forwarded-Proto, so
      ;; there's no header-based alternative to fall back on either -- without this, absolute
      ;; redirects would be built as http:// in production.
      biff/wrap-https-scheme
      biff.ring/wrap-resource
      biff.ring/wrap-internal-error
      biff.ring/wrap-ssl
      biff/wrap-log-requests
      ;; Must be outermost (last in this -> chain = first to run) so :biff.ring/* keys exist on
      ;; ctx before any of the above read them -- otherwise they silently fall back to their own
      ;; built-in defaults (e.g. wrap-ssl's :secure true), ignoring :biff.middleware/secure.
      wrap-biff-ring-compat))
