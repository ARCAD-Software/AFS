package com.arcadsoftware.email.internal;

import jakarta.activation.CommandInfo;
import jakarta.activation.CommandMap;
import jakarta.activation.DataContentHandler;

/**
 * Provides the MIME content handlers required by this API, without relying on mailcap discovery
 * (which fails under OSGi). Any other request is delegated to the previous CommandMap.
 * 
 * <p>Note: this changes the JVM wide default CommandMap.
 */
public final class MailContentHandlers extends CommandMap {

	private static boolean installed;

	private final CommandMap delegate;

	private MailContentHandlers(CommandMap delegate) {
		super();
		this.delegate = delegate;
	}

	public static synchronized void install() {
		if (!installed) {
			CommandMap.setDefaultCommandMap(new MailContentHandlers(CommandMap.getDefaultCommandMap()));
			installed = true;
		}
	}

	@Override
	public DataContentHandler createDataContentHandler(String mimeType) {
		if (mimeType != null) {
			switch (mimeType.toLowerCase(java.util.Locale.ROOT)) {
			case "text/plain": //$NON-NLS-1$
				return new com.sun.mail.handlers.text_plain();
			case "text/html": //$NON-NLS-1$
				return new com.sun.mail.handlers.text_html();
			case "text/xml": //$NON-NLS-1$
				return new com.sun.mail.handlers.text_xml();
			case "multipart/mixed": //$NON-NLS-1$
			case "multipart/alternative": //$NON-NLS-1$
			case "multipart/related": //$NON-NLS-1$
			case "multipart/report": //$NON-NLS-1$
				return new com.sun.mail.handlers.multipart_mixed();
			case "message/rfc822": //$NON-NLS-1$
				return new com.sun.mail.handlers.message_rfc822();
			case "multipart/signed": //$NON-NLS-1$
				return new org.bouncycastle.mail.smime.handlers.multipart_signed();
			case "application/pkcs7-mime": //$NON-NLS-1$
				return new org.bouncycastle.mail.smime.handlers.pkcs7_mime();
			case "application/x-pkcs7-mime": //$NON-NLS-1$
				return new org.bouncycastle.mail.smime.handlers.x_pkcs7_mime();
			case "application/pkcs7-signature": //$NON-NLS-1$
				return new org.bouncycastle.mail.smime.handlers.pkcs7_signature();
			case "application/x-pkcs7-signature": //$NON-NLS-1$
				return new org.bouncycastle.mail.smime.handlers.x_pkcs7_signature();
			default:
				break;
			}
		}
		return delegate.createDataContentHandler(mimeType);
	}

	@Override
	public CommandInfo[] getPreferredCommands(String mimeType) {
		return delegate.getPreferredCommands(mimeType);
	}

	@Override
	public CommandInfo[] getAllCommands(String mimeType) {
		return delegate.getAllCommands(mimeType);
	}

	@Override
	public CommandInfo getCommand(String mimeType, String cmdName) {
		return delegate.getCommand(mimeType, cmdName);
	}
}