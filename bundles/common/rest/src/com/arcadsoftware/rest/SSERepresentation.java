package com.arcadsoftware.rest;

import java.io.IOException;
import java.io.OutputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import org.codehaus.jettison.json.JSONArray;
import org.codehaus.jettison.json.JSONException;
import org.restlet.Response;
import org.restlet.data.CacheDirective;
import org.restlet.data.CharacterSet;
import org.restlet.data.Language;
import org.restlet.data.MediaType;
import org.restlet.data.Status;
import org.restlet.representation.OutputRepresentation;
import org.restlet.resource.ResourceException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * This Representation is used to send a Stream of Server Send Events. It use a multi-threaded queue of events to
 * communicate with the client.
 * 
 * <p>
 * Create an SSRRepresentation to manage the whole stream and return it from an HTTP call. Them call one of the {@link #pushEvent(String, JSONObject)} methods
 * to store the event from another Thread.
 * 
 * <p>
 * If required, the SSERepresentation can be reused to resume a broken connection, just call the {@link #resume(Response)} method, or {@link #resume(Response, String)}
 * before to use this Representation again. This can be used if the client initiate a HTTP call with the {@link #LAST_EVENT_HEADER}. To
 * allow the client to resume to an already sent message you have to activate the replay function by setting the {@link #setReplayActive(int)} with a positive number.
 * 
 * @author ARCAD Software
 * @see <a href="https://html.spec.whatwg.org/multipage/server-sent-events.html#server-sent-events">https://html.spec.whatwg.org/multipage/server-sent-events.html</a>
 */
public class SSERepresentation extends OutputRepresentation implements Cloneable {

	/**
	 * This HTTP Header may be used by a client to resume a connection with the server.
	 * 
	 * <p>
	 * The value of this header is a Long which is the ID of an event.
	 *  
	 * @see #resume(long)
	 */
	public final static String LAST_EVENT_HEADER = "Last-Event-ID"; //$NON-NLS-1$
	
	/**
	 * The "text/event-stream" is the Media type associated to Server Sent events.
	 */
	public final static MediaType TEXT_EVENTSTREAM = MediaType.register("text/event-stream", "Server Send Event stream"); //$NON-NLS-1$ //$NON-NLS-2$

	private final static int WORKING_STOP = 0;
	private final static int WORKING_STOPPING = 1;
	private final static int WORKING_RUNNING = 2;
	
	
	private static final record Event(String id, String event, Object data, int terminate) {}
	private static final String EMPTY_JSONOBJECT = "{}";
	private static final byte[] ID = "id: ".getBytes(StandardCharsets.UTF_8); //$NON-NLS-1$
	private static final byte[] EVENT = "\nevent: ".getBytes(StandardCharsets.UTF_8); //$NON-NLS-1$
	private static final byte[] DATA = "\ndata: ".getBytes(StandardCharsets.UTF_8); //$NON-NLS-1$
	private static final byte[] RETRY = "\nretry: ".getBytes(StandardCharsets.UTF_8); //$NON-NLS-1$
	private static final byte[] ENDEVENT = "\n\n".getBytes(StandardCharsets.UTF_8); //$NON-NLS-1$
	private static final Logger logger = LoggerFactory.getLogger(SSERepresentation.class);
	private static final long LOOP_DELAY = 75; 

	private final AtomicInteger working;
	private final AtomicBoolean connected;
	private final long pingDelay;
	private final ConcurrentLinkedQueue<Event> queue;
	private volatile ConcurrentLinkedQueue<Event> replay;
	private final ISSEIdGenerator currentId;
	private volatile int queueMaxSize;
	private volatile int replayMasSize;
	private final boolean shared;
	private volatile ISSERepresentationClosedCallback closedCallback;
	
	/**
	 * Pre-create a new Server Send Event stream.
	 * 
	 * <p>
	 * In that case the SSErepresentation will have to be resumed when it is used for the first time.
	 */
	public SSERepresentation() {
		this((Response) null, Language.ENGLISH_US, 0);
	}
	
	/**
	 * Pre-create a new Server Send Event stream.
	 * 
	 * <p>
	 * In that case the SSErepresentation will have to be resumed when it is used for the first time.
	 * 
	 * @param language The Language used in this stream.
	 */
	public SSERepresentation(Language language) {
		this((Response) null, language, 0);
	}
	
	/**
	 * Create a new Server Send Event stream, just in time, when the client ask for it.
	 * 
	 * @param response The actual HTTP Response object, it require dedicated configuration to correctly process this representation.
	 * @param language The Language used in this stream.
	 */
	public SSERepresentation(Response response, Language language) {
		this(response, language, 0);
	}

	/**
	 * Create a new Server Send Event stream, with a "keep alive" ping mechanism.
	 * 
	 * <p>
	 * By default the "ping" event is an event with "ping" as name and an empty JSON object as data.
	 * 
	 * @param response The actual HTTP Response object, it require dedicated configuration to correctly process this representation.
	 * @param language The Language used in this stream.
	 * @param pingDelay The delay of inactivity between each ping event, a null of negative value disable this message. The delay is given in milli-seconds.
	 */
	public SSERepresentation(Response response, Language language, long pingDelay) {
		super(TEXT_EVENTSTREAM);
		setCharacterSet(CharacterSet.UTF_8);
		setLanguages(Arrays.asList(language));
		working = new AtomicInteger(WORKING_RUNNING);
		if (pingDelay < 10) {
			this.pingDelay = 0;
		} else {
			this.pingDelay = pingDelay;
		}
		queue = new ConcurrentLinkedQueue<>();
		shared = false;
		currentId = new SSELongIdGenerator();
		connected = new AtomicBoolean(false);
		setResponse(response);
	}

	/**
	 * Create a new Server Send Event stream, with a "keep alive" ping mechanism and a ID counter generator which can be used to generate complex ID.
	 * 
	 * <p>
	 * By default the "ping" event is an event with "ping" as name and an empty JSON object as data.
	 * 
	 * @param idCounter The ID counter.
	 * @param response The actual HTTP Response object, it require dedicated configuration to correctly process this representation.
	 * @param language The Language used in this stream.
	 * @param pingDelay The delay of inactivity between each ping event, a null of negative value disable this message. The delay is given in milli-seconds.
	 */
	public SSERepresentation(ISSEIdGenerator idCounter, Response response, Language language, long pingDelay) {
		super(TEXT_EVENTSTREAM);
		setCharacterSet(CharacterSet.UTF_8);
		setLanguages(Arrays.asList(language));
		working = new AtomicInteger(WORKING_RUNNING);
		if (pingDelay < 10) {
			this.pingDelay = 0;
		} else {
			this.pingDelay = pingDelay;
		}
		queue = new ConcurrentLinkedQueue<>();
		shared = true;
		currentId = idCounter;
		connected = new AtomicBoolean(false);
		setResponse(response);
	}

	/*
	 * Only used to clone the representation.
	 */
	private SSERepresentation(ISSEIdGenerator currentId, Language language, long pingDelay) {
		super(TEXT_EVENTSTREAM);
		setCharacterSet(CharacterSet.UTF_8);
		setLanguages(Arrays.asList(language));
		working = new AtomicInteger(WORKING_RUNNING);
		if (pingDelay < 10) {
			this.pingDelay = 0;
		} else {
			this.pingDelay = pingDelay;
		}
		queue = new ConcurrentLinkedQueue<>();
		shared = false;
		this.currentId = currentId;
		connected = new AtomicBoolean(false);
	}

	/**
	 * Set the response with the required Headers and assign this representation as the entity of it.
	 * 
	 * @param response may be null.
	 */
	protected void setResponse(Response response) {
		if (response != null) {
			response.setCacheDirectives(Arrays.asList(CacheDirective.noCache()));
			response.setEntity(this);
			response.setStatus(Status.SUCCESS_OK);
			logger.debug("SSERepresentation attached to an HTTP Response."); //$NON-NLS-1$
		}
	}

	@Override
	public void write(OutputStream outputStream) throws IOException {
		connected.set(true);
		try {
			long delay = pingDelay;
			while (working.get() > WORKING_STOP) {
				Event event = queue.poll();
				if (event == null) {
					if (working.get() == WORKING_STOPPING) {
						working.set(WORKING_STOP);
						logger.debug("SSERepresentation ending pending..."); //$NON-NLS-1$
						break;
					}
					// Wait a little...
					try {
						Thread.sleep(LOOP_DELAY);
						// Only terminate here is the stream must stop now.
						if (working.get() == WORKING_STOP) {
							return;
						}
					} catch (InterruptedException e) {
						working.set(WORKING_STOP);
						return;
					}
					event = queue.poll();
					// There is still no event to send...
					if ((event == null) && (pingDelay > 0)) {
						// test if we are still working...
						if (working.get() == WORKING_STOPPING) {
							working.set(WORKING_STOP);
							logger.debug("SSERepresentation ending skip ping..."); //$NON-NLS-1$
							break;
						}
						// check if it is time to send a ping event...
						delay -= LOOP_DELAY;
						if (delay <= 0) {
							// Do not store the ping event in the replay...
							sendEvent(outputStream, new Event(currentId.getAndIncrement(), "ping", getPingObject(), 0)); //$NON-NLS-1$
							delay = pingDelay;
							continue;
						}
					}
				}
				if (event != null) {
					if (pingDelay > 0) {
						delay = pingDelay;
					}
					sendEvent(outputStream, event);
					if (replay != null) {
						synchronized (this) {
							if (replay != null) {
								replay.add(event);
								if (replay.size() > replayMasSize) {
									replay.poll();
								}
							}
						}
					}
					if (event.terminate != 0) {
						logger.debug("SSERepresentation ending final event."); //$NON-NLS-1$
						working.set(WORKING_STOP);
						break;
					}
				}
			}
		} catch (Exception e) {
			logger.debug("SSERepresentation catch exception: " + e.getLocalizedMessage()); //$NON-NLS-1$
			throw e;
		} finally {
			connected.set(false);
			disconnected();
		}
		logger.debug("SSERepresentation Disconnected."); //$NON-NLS-1$
	}
	
	protected synchronized void disconnected() {
		if (closedCallback != null) {
			try {
				closedCallback.connectionClosed(this);
			} catch (Exception e) {
				logger.error("Error while closing the Upstream SSE representation.", e);
			}
		}
	}

	/**
	 * Write the given event message to the OutPutStream.
	 * 
	 * @param outputStream the OutPutStream to write the event message. 
	 * @param event The event to send...
	 * @throws IOException
	 */
	protected void sendEvent(final OutputStream outputStream, final Event event) throws IOException {
		if (event != null) { 
			try {
				outputStream.write(ID);
				outputStream.write(event.id.getBytes(StandardCharsets.UTF_8));
				if (event.event != null) {
					outputStream.write(EVENT);
					outputStream.write(event.event.getBytes(StandardCharsets.UTF_8));
				}
				outputStream.write(DATA);
				if (event.data != null) {
					outputStream.write(event.data.toString().getBytes(StandardCharsets.UTF_8));
				}
				if (event.terminate > 0) {
					outputStream.write(RETRY);
					outputStream.write(Integer.toString(event.terminate).getBytes(StandardCharsets.UTF_8));
				}
				outputStream.write(ENDEVENT);
				outputStream.flush();
				logger.debug("Event {} pushed.", event.id);
			} catch (IOException e) {
				logger.debug("SSERepresentation Error during event push: " + e.getLocalizedMessage(), e);
				working.set(WORKING_STOP);
				throw e;
			}
		}
	}

	/**
	 * Return the JSON Object used in the "ping" keep alive message.
	 * @return
	 */
	protected Object getPingObject() {
		return EMPTY_JSONOBJECT;
	}

	/**
	 * This method allow to terminate the Stream, if the parameter <code>keepWaitingEvents</code> is true
	 * then the stream will wait to send all remaining events before to ends.
	 *  
	 * @param keepWaitingEvents If false the event Queue is cleared now and the stream is terminated.
	 */
	public void terminateEventStream(boolean keepWaitingEvents) {
		if (!keepWaitingEvents) {
			queue.clear();
			logger.debug("Terminate SSERepresentation");
			working.set(WORKING_STOP);
		} else {
			logger.debug("Graceful terminate SSERepresentation");
			working.set(WORKING_STOPPING);
		}
	}
	
	/**
	 * Send a Ping event asynchronously.
	 * 
	 * <p>
	 * Sending this event reset the Ping delay.
	 * 
	 */
	public void pushPingEvent() {
		pushTerminateEvent("ping", getPingObject(), 0); //$NON-NLS-1$
	}
	
	/**
	 * Send an anonymous event with the given data.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param data The event data, may be null.
	 */
	public void pushEvent(Object data) {
		pushTerminateEvent(null, data, 0);
	}
	
	/**
	 * Send an event.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param event The event name, may be null.
	 * @param data The event data, may be null.
	 */
	public void pushEvent(String event, Object data) {
		pushTerminateEvent(event, data, 0);
	}

	/**
	 * Send a last anonymous event with the given data and close the connection.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param data The event data, may be null.
	 */
	public void pushTerminateEvent(Object data) {
		pushTerminateEvent(null, data, -1);
	}
	
	/**
	 * Send a last anonymous event with the given data and close the connection.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param data The event data, may be null.
	 * @param retry a positive, non null, delay in milli-second sent to the client to wait before to resume this stream connection.
	 */
	public void pushTerminateEvent(Object data, int retry) {
		if (retry > 0) {
			pushTerminateEvent(null, data, retry);
		}
	}
	
	/**
	 * Send a last event and close the connection.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param event The event name, may be null.
	 * @param data The event data, may be null.
	 */
	public void pushTerminateEvent(String event, Object data) {
		pushTerminateEvent(event, data, -1);
	}
	
	/**
	 * Send a last event and close the connection.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param event The event name, may be null.
	 * @param data The event data, may be null.
	 * @param retry a positive delay in milli-second sent to the client to wait before to resume 
	 * 		this stream connection. A zero value will not terminate the stream. A negative value 
	 * 		will terminate it without any other information.
	 */
	public void pushTerminateEvent(String event, Object data, int retry) {
		if (working.get() > WORKING_STOPPING) {
			queue.offer(new Event(currentId.getAndIncrement(), event, data, retry));
			if ((queueMaxSize > 0) && (queue.size() > queueMaxSize)) {
				queue.poll();
			}
		}
	}

	/**
	 * Send a set of anonymous events.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param datas An Array of JSONObjects. May be null or empty, but must only content JSONObjects.
	 * @throws ResourceException If the Array content other object than JSONObjects.
	 */
	public void pushEvents(JSONArray datas) throws ResourceException {
		pushEvents(null, datas);
	}
	
	/**
	 * Send a set of events.
	 * 
	 * <p>
	 * The events are always sent asynchronously. 
	 * 
	 * @param event The events name, may be null. The same name is used for all events.
	 * @param datas An Array of JSONObjects. May be null or empty, but must only content JSONObjects.
	 * @throws ResourceException If the Array content other object than JSONObjects.
	 */
	public void pushEvents(String event, JSONArray datas) throws ResourceException {
		if ((datas != null) && (working.get() > WORKING_STOPPING)) {
			for (int i = 0; i < datas.length(); i++) {
				try {
					queue.offer(new Event(currentId.getAndIncrement(), event, datas.get(i), 0));
				} catch (JSONException e) {
					throw new ResourceException(Status.SERVER_ERROR_INTERNAL, "Only JSON Object are allowed as Server Send Event Data.");
				}
			}
			if (queueMaxSize > 0) {
				while (queue.size() > queueMaxSize) {
					queue.poll();
				}
			}
		}
	}
	
	/**
	 * Resume the Stream. This method must be called before to use it in a new HHTP response. 
	 * 
	 * <p>
	 * A positive number ensure that the first event back will have an ID higher or equals to 
	 * the given number. a negative number indicate that only the latest event will be sent. 
	 * For instance, if the header value is 135, then the first event sent will have at least 
	 * and ID higher or equals to 135. Note that it is not possible to send back an event already 
	 * sent. If the header value is -3 only the lasted three event waiting to be sent will be 
	 * sent back. So to resume the stream to the latest event to be sent you can set the header 
	 * value to -1.
	 * 
	 * <p>
	 * Note that resuming a terminated SSERepresentation may lead to unexpected results.
	 * 
	 * @param response The actual HTTP Response object, it require dedicated configuration to 
	 *        correctly process this representation.
	 * @param id if not null ensure that the first event sent will have an ID at least 
	 *        equal to this value. If required currently waiting message will be purged if their ID is to low.
	 */
	public void resume(final Response response, final String id) {
		disconnect(true);
		if (id != null) {
			if (currentId.possess(id)) {
				if (replay != null) {
					synchronized (this) {
						if (replay != null) {
							// Restore the queue and the historic to the actual current state...
							ArrayList<Event> temp = new ArrayList<>();
							ArrayList<Event> rtemp = new ArrayList<>();
							Event e = replay.poll();
							boolean found = false;
							while (e != null) {
								if (found) {
									temp.add(e);
								} else if (e.id.equals(id)) {
									found = true;
									temp.add(e);
								} else {
									rtemp.add(e);
								}
								e = replay.poll();
							}
							replay.addAll(rtemp);
							if (found) {
								e = queue.poll();
								while (e != null) {
									temp.add(e);
									e = queue.poll();
								}
								queue.addAll(temp);
							}
						}
					}
				}
			} else {
				// Clear the not sent messages
				if (replay != null) {
					synchronized (this) {
						if (replay == null) {
							queue.clear();
						} else {
							Event e = queue.poll();
							while (e != null) {
								replay.add(e);
								e = queue.poll();
								while (replay.size() > replayMasSize) {
									replay.poll();
								}
							}
						}
					}
				} else {
					queue.clear();
				}
				currentId.reset(id);
			}
		} else {
			queue.clear();
			if (replay != null) {
				synchronized (this) {
					if (replay != null) {
						replay.clear();
					}
				}
			}
		}
		// Restart the streaming...
		working.set(WORKING_RUNNING);
		setResponse(response);
		setAvailable(true);
	}

	/**
	 * Resume the Stream. This method must be called before to use it in a new HHTP response. 
	 * 
	 * @param response The actual HTTP Response object, it require dedicated configuration to correctly process this representation.
	 * @see #resume(Response, long)
	 */
	public void resume(final Response response) {
		disconnect(true);
		working.set(WORKING_RUNNING);
		setResponse(response);
		setAvailable(true);
	}

	/**
	 * Force the representation to stop the current working thread...
	 */
	protected void disconnect(boolean wait) {
		if (connected.get()) {
			logger.debug("SSERepresentation force to stop other pending connection.");
			synchronized (this) {
				if (connected.get()) {
					working.set(WORKING_STOP);
				}
			}
			if (connected.get()) {
				try {
					Thread.sleep(60);
				} catch (InterruptedException e) {
					return;
				}
				// force to end any other run...
				if (working.get() > WORKING_STOP) {
					logger.debug("SSERepresentation pending connection still working... killing it.");
					working.set(WORKING_STOP);
					if (wait) {
						try {
							Thread.sleep(50);
						} catch (InterruptedException e) {
							return;
						}
						int t = 0;
						while (connected.get() && (t++ < 100)) {
							try {
								Thread.sleep(50);
							} catch (InterruptedException e) {
								return;
							}
						}
						// should be ok here (or the other thread may be stuck !)
					}
				}
			}				
		}
	}

	/**
	 * Return true if the Stream is currently sending events to the client, or waiting a client connection to send them.
	 * 
	 * <p>
	 * This method may have a different value from {@link #isConnected()} is an error occurs during connection.
	 *  
	 * @return true if this Stream is active, or accumulating events to sent.
	 * @see #isConnected()
	 */
	public boolean isWorking() {
		int i = working.get();
		return (i == WORKING_RUNNING) || ((i == WORKING_STOPPING) && !queue.isEmpty());
	}
	
	/**
	 * Return true if the stream is currently trying to send event. 
	 * 
	 * <p>
	 * If this method return false there is no chance that new events will be sent to the client, except if the client send a new request and this stream is resumed.
	 * 
	 * @return true is this stream is "connected" to the client.
	 * @see #isWorking()
	 * @see #resume(Response, long)
	 */
	public boolean isConnected() {
		return connected.get();
	}

	/**
	 * Get the current limit of event waiting to be send to the client.
	 * 
	 * <p>
	 * Default value is zero, there is no limitation.
	 * 
	 * <p>
	 * Please note that setting no limitation may lead to memory leak.
	 * 
	 * @return
	 */
	public int getQueueMaxSize() {
		return queueMaxSize;
	}

	/**
	 * Set the limit of event stored in the waiting list. When this limit is reach
	 * older message are removed even if they are not sent to the client.
	 * 
	 * @param queueMaxSize any negative value disable this limitation.
	 */
	public void setQueueMaxSize(int queueMaxSize) {
		if (queueMaxSize < 0) {
			this.queueMaxSize = 0;
		} else {
			this.queueMaxSize = queueMaxSize;
		}
	}
	
	/**
	 * If true the the SSE stream will record event sent allowing to the client to resume the stream.
	 *   
	 * @return
	 */
	public boolean isReplayActive() {
		return replay != null;
	}
	
	/**
	 * Define the number of events to keep in the historic log.
	 * 
	 * <p>
	 * Depending on the number of message generally send through this channel choose the most lower number as it will consume the server memory.
	 * 
	 * @param size a null or negative size disable the replay option.
	 */
	public void setReplayActive(int size) {
		if (size > 0) {
			replayMasSize = size;
			if (replay == null) {
				synchronized (this) {
					if (replay == null) {
						replay = new ConcurrentLinkedQueue<>();
					}
				}
			}
		} else if (replay != null) {
			synchronized (this) {
				if (replay != null) {
					replay = null;
				}
			}
		}
	}

	/**
	 * Get a new SSE Stream corresponding to the current state of this one.
	 * 
	 * <p>
	 * The returned stream is not associated to any Response and is stoped. 
	 * It need to be resumed by the caller.
	 * 
	 * @return a non null SSERepresentation object.
	 */
	@Override
	public SSERepresentation clone() {
		final SSERepresentation result;
		if (shared) {
			result = new SSERepresentation(currentId, null, getLanguages().get(0), pingDelay);
		} else {
			result = new SSERepresentation(currentId.clone(), getLanguages().get(0), pingDelay);
		}
		result.working.set(WORKING_STOP);
		synchronized (this) {
			if (replay != null) {
				result.replay = new ConcurrentLinkedQueue<>();
				result.replay.addAll(replay);
				result.replayMasSize = replayMasSize;
			}
			result.queueMaxSize = queueMaxSize;
			result.queue.addAll(queue);
		}
		return result;
	}

	/**
	 * Return true if the given event identifier can be associated to a message sent by this Event stream.
	 *  
	 * @param id
	 * @return
	 */
	public boolean isAnID(String id) {
		if (shared) {
			if (replay != null) {
				for (Event e: replay.toArray(new Event[replay.size()])) {
					if (e.id.equals(id)) {
						return true;
					}
				}
			}
			for (Event e: queue.toArray(new Event[queue.size()])) {
				if (e.id.equals(id)) {
					return true;
				}
			}
			return false;
		}
		return currentId.possess(id);
	}

	public ISSERepresentationClosedCallback getClosedCallbak() {
		return closedCallback;
	}

	public void setClosedCallbak(ISSERepresentationClosedCallback closedCallbak) {
		this.closedCallback = closedCallbak;
	}
	
}
