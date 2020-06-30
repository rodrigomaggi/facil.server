/* $Id: appwindow.prg,v 1.3 2004/02/07 14:18:07 likewolf Exp $ */

/* Application main window
 *
 * Demonstrates a typical application window, with menubar, toolbar, statusbar.
 * TOFIX: Leaves memory allocated. See source for some info.
 */

#include "xbgtk.ch"

/* Public variables */
MEMVAR oWindow


PROCEDURE menuitem_cb (nAction, oWidget)

    LOCAL oDialog
    PUBLIC oWindow

    oDialog = GtkMessageDialog():new (oWindow, GTK_DIALOG_DESTROY_WITH_PARENT, ;
    				GTK_MESSAGE_INFO, GTK_BUTTONS_CLOSE, ;
    				"You selected or toggled the menu item: " + ;
    				gtk_item_factory_path_from_widget (oWidget))
    oDialog:connect ("response", {|| oDialog:destroy (), .F. })
    oDialog:show ()

RETURN


PROCEDURE toolbar_cb (oButton, oWindow)

    LOCAL oDialog

    oDialog = GtkMessageDialog():new (oWindow, GTK_DIALOG_DESTROY_WITH_PARENT, ;
    				      GTK_MESSAGE_INFO, GTK_BUTTONS_CLOSE, ;
    				      "You selected a toolbar button")
    oDialog:connect ("response", {|| oDialog:destroy (), .F. })
    oDialog:show ()

RETURN


PROCEDURE register_stock_icons
    /* FIX: Leaves memory referenced! Probably bug in oFactory and oIconset
       constructors */

    LOCAL aItems, oFactory, oPixbuf, oTransparent, oIconSet

    aItems = {{"demo-gtk-logo", "_GTK!", 0, 0, ""}}
    
    /* Register our stock items */
    gtk_stock_add (aItems)
    
    /* Add our custom icon factory to the list of defaults */
    oFactory = GtkIconFactory():new ()
    oFactory:add_default ()

    oPixbuf = NIL
    IF file ("gtk-logo-rgb.gif")
        oPixbuf = gdk_pixbuf_new_from_file ("gtk-logo-rgb.gif")
    ENDIF
    /* Register icon to accompany stock item */
    IF oPixbuf != NIL
        /* The gtk-logo-rgb icon has a white background, make it transparent */
        oTransparent = oPixbuf:add_alpha (.T., chr (255), chr (255), chr (255))
	oIconSet = GtkIconSet():new_from_pixbuf (oTransparent)
	oFactory:add ("demo-gtk-logo", oIconSet)
	oIconset:unref ()
	oTransparent:unref ()
	oPixbuf:unref ()
    ELSE
	? "failed to load GTK logo for toolbar"
    ENDIF
    /* Drop our reference to the factory, GTK will hold a reference. */
    oFactory:unref ()

RETURN


PROCEDURE update_statusbar (oBuffer, oStatusbar)

    LOCAL nCount, oIter, nRow, nCol

    /* clear any previous message, underflow is allowed */
    oStatusbar:pop (0)
    nCount = oBuffer:get_char_count ()
    oIter = oBuffer:get_iter_at_mark (oBuffer:get_insert ())
    nRow = oIter:get_line ()
    nCol = oIter:get_line_offset ()
    oStatusbar:push (0, "Cursor at row " + ltrim (str (nRow)) + " column " + ;
    		     ltrim (str (nCol)) + " - " + ltrim (str (nCount)) + ;
    		     " chars in document")

RETURN


PROCEDURE mark_set_callback (oBuffer, oNewLocation, oMark, oStatusbar)

    update_statusbar (oBuffer, oStatusbar)

RETURN


PROCEDURE demo_appwindow

    LOCAL aMenuItems, bMenuCb
    LOCAL oTable, oAccelGroup, oItemFactory, oToolbar, oSw, oContents, oBuffer
    LOCAL oStatusBar
    PUBLIC oWindow

    bMenuCb = { |o,c,w| menuitem_cb (o, c, w) }
    aMenuItems = { ;
        {"/_File",		NIL,	NIL,	 "<Branch>" }, ;
        {"/File/tearoff1",	NIL,	bMenuCb, "<Tearoff>"}, ;
        {"/File/_New",	"<control>N",	bMenuCb, "<StockItem>", GTK_STOCK_NEW}, ;
        {"/File/_Open",	"<control>O",	bMenuCb, "<StockItem>", GTK_STOCK_OPEN}, ;
        {"/File/_Save",	"<control>S",	bMenuCb, "<StockItem>", GTK_STOCK_SAVE}, ;
        {"/File/Save _As...",	NIL,	bMenuCb, "<StockItem>", GTK_STOCK_SAVE}, ;
        {"/File/sep1",		NIL,	bMenuCb, "<Separator>"}, ;
        {"/File/_Quit",	"<control>Q",	bMenuCb, "<StockItem>", GTK_STOCK_QUIT}, ;
        {"/_Preferences",		NIL,	NIL, "<Branch>"}, ;
        {"/_Preferences/_Color",	NIL,	NIL, "<Branch>"}, ;
        {"/_Preferences/Color/_Red",	NIL,bMenuCb, "<RadioItem>"}, ;
        {"/_Preferences/Color/_Green",	NIL,bMenuCb, "/Preferences/Color/Red"},;
        {"/_Preferences/Color/_Blue",	NIL,bMenuCb, "/Preferences/Color/Red"},;
        {"/_Preferences/_Shape",	NIL,	NIL, "<Branch>"}, ;
        {"/_Preferences/Shape/_Square",	NIL,bMenuCb, "<RadioItem>"}, ;
        {"/_Preferences/Shape/_Rectangle", NIL, bMenuCb, "/Preferences/Shape/Square"}, ;
        {"/_Preferences/Shape/_Oval",	NIL,bMenuCb, "/Preferences/Shape/Rectangle"}, ;
        {"/_Help",		NIL,	NIL, "<Branch>"}, ;
        {"/Help/_About",	NIL,bMenuCb, ""} ;
    }
    /*   If you wanted this to be right justified you would use
     *   "<LastBranch>", not "<Branch>".  Right justified help menu items
     *   are generally considered a bad idea now days.
     */

    register_stock_icons ()
    
    /* Create the toplevel window */
    oWindow = GtkWindow():new ()
    oWindow:set_title ("Application Window")
    /* oWindow:connect ("destroy", {|o,e| gtk_main_quit(), .F. })
       oWindow:connect ("delete-event", {|o,e| .F. }) */

    oTable = GtkTable():new (1, 4, .F.)
    oWindow:add (oTable)

    /* Create the menubar */
    oAccelGroup = GtkAccelGroup():new ()
    oWindow:add_accel_group (oAccelGroup)
    oItemFactory = GtkItemFactory():new (gtk_menu_bar_get_type (), "<main>", oAccelGroup)
    oWindow:set_data_unref ("<main>", oItemFactory)
    oAccelGroup:unref ()

    /* create menu items */
    oItemFactory:create_items (aMenuItems, oWindow)
    
    oTable:attach (oItemFactory:get_widget ("<main>"),		;
    		   0, 1,			0, 1,		;
    		   GTK_EXPAND + GTK_FILL,	0,		;
    		   0,				0)
    		/* X direction		Y direction */

    /* Create the toolbar */
    oToolbar = GtkToolbar():new ()
    oToolbar:insert_stock (GTK_STOCK_OPEN, ;
    			   "This is a demo button with a 'open' icon", ;
    			   NIL, {|o,p| toolbar_cb(o, oWindow), .F. }, -1)
    oToolbar:insert_stock (GTK_STOCK_CLOSE, ;
    			   "This is a demo button with a 'close' icon", ;
    			   NIL, {|o,p| toolbar_cb(o, oWindow), .F.}, -1)    
    oToolbar:append_space ()

    oToolbar:insert_stock ("demo-gtk-logo", ;
    			   "This is a demo button with a 'gtk' icon", ;
    			   NIL, {|o,p| toolbar_cb(o, oWindow), .F.}, -1)    

    oTable:attach (oToolbar,				;
    		   0, 1,			1, 2,	;
    		   GTK_EXPAND + GTK_FILL,	0,	;
    		   0,				0)
    		/* X direction		Y direction */

    /* Create document */
    oSw = GtkScrolledWindow():new ()
    oSw:set_policy (GTK_POLICY_AUTOMATIC, GTK_POLICY_AUTOMATIC)
    oSw:set_shadow_type (GTK_SHADOW_IN)
    oTable:attach (oSw,							;
    		   0, 1,			2, 3,			;
    		   GTK_EXPAND + GTK_FILL,	GTK_EXPAND + GTK_FILL,	;
    		   0,				0)
    		/* X direction		Y direction */

    oWindow:set_default_size (200, 200)
    
    oContents = GtkTextView():new ()
    oSw:add (oContents)

    /* Create statusbar */
    oStatusbar = GtkStatusbar():new ()
    oTable:attach (oStatusbar,				;
    		   0, 1,			3, 4,	;
    		   GTK_EXPAND + GTK_FILL,	0,	;
    		   0,				0)
    		/* X direction		Y direction */

    oBuffer = oContents:get_buffer ()
    oBuffer:connect ("changed", {|b| update_statusbar (b, oStatusbar), .F.})
    oBuffer:connect ("mark_set", {|b,n,m| mark_set_callback (b, n, m, oStatusbar), .F.})
    update_statusbar (oBuffer, oStatusbar)

    oWindow:show_all ()
    /* gtk.main() */

RETURN

