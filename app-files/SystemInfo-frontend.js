
// This front-end has no back-end of its own.  It uses that of another application, at these addresses.
// In production, the back-end must allow this front-end's address if it is not the same (cors.allowed.origins in
// the web.xml of the back-end).
SystemInfo.developmentBackendUrl = 'http://' + window.location.hostname + ':8001';
//SystemInfo.backendUrl = 'https://[YOUR-URL]/[back-end]';
