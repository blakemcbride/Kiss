package org.kissweb.oauth.as;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.kissweb.json.JSONObject;

/**
 * For a resource server running with the authorization server: whether an
 * otherwise valid access token belongs to a client that has since been
 * removed, or is no longer on the approved list.  Access tokens are self
 * contained, so without this they work until they expire.
 */
public final class IssuedTokenCheck {

    private static final Logger logger = LogManager.getLogger(IssuedTokenCheck.class);

    private IssuedTokenCheck() { }

    /**
     * Check the client of a token whose signature and claims are valid.
     * Tokens from another issuer, or without a {@code client_id}, pass.
     *
     * @param claims the token's claims
     * @return true if the token must be refused, including when the check fails
     */
    public static boolean isRefused(JSONObject claims) {
        try {
            final AuthorizationServerConfig cfg = AuthorizationServerConfig.get();
            if (!cfg.isEnabled())
                return false;
            String issuer = claims.getString("iss", "");
            while (issuer.endsWith("/"))
                issuer = issuer.substring(0, issuer.length() - 1);
            final String clientId = claims.getString("client_id", null);
            if (clientId == null || !issuer.equals(cfg.getIssuer()))
                return false;
            if (ClientStore.get().isRemoved(clientId))
                return true;
            final String allowList = cfg.getRedirectUriAllowList();
            if (allowList == null)
                return false;
            final RegisteredClient client = ClientStore.get().get(clientId);
            return client == null || !RedirectUris.isApproved(client, allowList);
        } catch (RuntimeException e) {
            logger.error("Could not check the client of an access token", e);
            return true;
        }
    }
}
