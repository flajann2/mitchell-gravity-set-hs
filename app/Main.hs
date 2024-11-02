{-# LANGUAGE OverloadedStrings #-}

import Graphics.UI.GLFW as GLFW
import Graphics.Rendering.OpenGL as GL
import Control.Monad (unless, void, zipWithM_)

import Data.IORef (newIORef, readIORef, modifyIORef)

-- Function to create a dodecahedron with different colored faces
drawDodecahedron :: IO ()
drawDodecahedron = do
    let vertices :: [(GLfloat, GLfloat, GLfloat)]
        vertices = [ (-1, -1, -1), (1, -1, -1), (1, 1, -1), (-1, 1, -1)
                   , (-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)
                   , (0, -1.6180339887, 1), (0, -1.6180339887, -1)
                   , (0, 1.6180339887, 1), (0, 1.6180339887, -1)
                   ]
    let faces = [ [0, 8, 4], [0, 4, 9], [0, 9, 2], [0, 2, 8]
                , [5, 11, 6], [5, 6, 10], [5, 10, 3], [5, 3, 11]
                , [7, 8, 2], [7, 2, 10], [7, 10, 6], [7, 6, 11]
                ]

    let colors :: [GL.Color3 GLfloat]               
        colors = [ GL.Color3 1.0 0.0 0.0   -- Red
                 , GL.Color3 0.0 1.0 0.0   -- Green
                 , GL.Color3 0.0 0.0 1.0   -- Blue
                 , GL.Color3(1.0) (1.0) (0.0) -- Yellow
                 , GL.Color3(0.0) (1.0) (1.0) -- Cyan
                 , GL.Color3(1.0) (0.0) (1.0) -- Magenta
                 , GL.Color3(0.5) (0.5) (0.5) -- Gray
                 , GL.Color3(1.0) (0.5) (0.5) -- Light Red
                 , GL.Color3(0.5) (1.0) (0.5) -- Light Green
                 , GL.Color3(0.5) (0.5) (1.0) -- Light Blue
                 , GL.Color3(1.0) (1.0) (0.5) -- Light Yellow
                 , GL.Color3(0.5) (1.0) (1.0)] -- Light Cyan

    GL.renderPrimitive GL.Polygon $ zipWithM_ (\[a,b,c] color -> do
        let (x,y,z) = vertices !! a
        GL.color color
        GL.vertex $ GL.Vertex3 x y z) faces colors

main :: IO ()
main = do
    -- Initialize GLFW
    void $ GLFW.init

    -- Create a windowed mode window and its OpenGL context
    Just window <- GLFW.createWindow 800 600 "Rotating Dodecahedron" Nothing Nothing
    GLFW.makeContextCurrent (Just window)

    -- Set up rotation angle state
    angleRef <- newIORef (0.0 :: GLfloat)

    -- Set clear color and shading model
    GL.clearColor $= GL.Color4 0.2 0.2 0.2 1
    GL.shadeModel $= GL.Smooth

    -- Main loop
    let loop = do
            -- Update rotation angle
            modifyIORef angleRef (+0.30)

            -- Clear the screen and depth buffer
            GL.clear [GL.ColorBuffer]
            GL.loadIdentity
            
            -- Rotate the dodecahedron around the Y axis
            angle <- readIORef angleRef
            GL.rotate angle (GL.Vector3 (0 :: GLfloat) (1 :: GLfloat) (0 :: GLfloat))

            -- Draw the dodecahedron with colors
            drawDodecahedron

            -- Swap front and back buffers
            GLFW.swapBuffers window
            
            -- Poll for and process events
            GLFW.pollEvents

            -- Continue the loop until the window is closed
            shouldClose <- GLFW.windowShouldClose window
            unless shouldClose loop

    loop

    -- Cleanup and exit
    GLFW.destroyWindow window
    GLFW.terminate






-- The code here has a type mismatch problem that Perplexity cannot resolve
-- so we'll have to do this by hand. But this is just example code, so
-- I'll deal with this later.

--- {-# LANGUAGE OverloadedStrings #-}
--- module Main where
--- 
--- import Graphics.UI.GLFW as GLFW
--- import Graphics.Rendering.OpenGL as GL
--- import Control.Monad (unless, void, zipWithM_)
--- import Data.IORef (newIORef, readIORef, modifyIORef)
--- 
--- -- Function to create a dodecahedron with different colored faces
--- drawDodecahedron :: IO ()
--- drawDodecahedron = do
---     let vertices :: [(GLfloat, GLfloat, GLfloat)]
---         vertices = [ (-1, -1, -1), (1, -1, -1), (1, 1, -1), (-1, 1, -1)
---                    , (-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)
---                    , (0, -1.6180339887, 1), (0, -1.6180339887, -1)
---                    , (0, 1.6180339887, 1), (0, 1.6180339887, -1)
---                    ]
---     let faces = [ [0, 8, 4], [0, 4, 9], [0, 9, 2], [0, 2, 8]
---                 , [5, 11, 6], [5, 6, 10], [5, 10, 3], [5, 3, 11]
---                 , [7, 8, 2], [7, 2, 10], [7, 10, 6], [7, 6, 11]
---                 ]
---     let colors :: [GL.Color3 GLfloat]
---         colors = [ GL.Color3 (1.0 :: GLfloat) 0.0 0.0   -- Red
---                  , GL.Color3 (0.0 :: GLfloat) 1.0 0.0   -- Green
---                  , GL.Color3 (0.0 :: GLfloat) 0.0 1.0   -- Blue
---                  , GL.Color3 (1.0 :: GLfloat) (1.0 :: GLfloat) 0.0 -- Yellow
---                  , GL.Color3 (0.0 :: GLfloat) (1.0 :: GLfloat) (1.0 :: GLfloat) -- Cyan
---                  , GL.Color3 (1.0 :: GLfloat) 0.0 (1.0 :: GLfloat) -- Magenta
---                  , GL.Color3 (0.5 :: GLfloat) (0.5 :: GLfloat) (0.5 :: GLfloat) -- Gray
---                  , GL.Color3 (1.0 :: GLfloat) (0.5 :: GLfloat) (0.5 :: GLfloat) -- Light Red
---                  , GL.Color3 (0.5 :: GLfloat) (1.0 :: GLfloat) (0.5 :: GLfloat) -- Light Green
---                  , GL.Color3 (0.5 :: GLfloat) (0.5 :: GLfloat) (1.0 :: GLfloat) -- Light Blue
---                  , GL.Color3 (1.0 :: GLfloat) (1.0 :: GLfloat) (0.5 :: GLfloat) -- Light Yellow
---                  , GL.Color3 (0.5 :: GLfloat) (1.0 :: GLfloat) (1.0 :: GLfloat)] -- Light Cyan
--- 
---     GL.renderPrimitive GL.Polygon $ zipWithM_ (\[a,b,c] color -> do
---         let (x,y,z) = vertices !! a
---         GL.color color
---         GL.vertex $ GL.Vertex3 x y z) faces colors
--- 
--- main :: IO ()
--- main = do
---     -- Initialize GLFW
---     void $ GLFW.init
--- 
---     -- Create a windowed mode window and its OpenGL context
---     Just window <- GLFW.createWindow 640 480 "Rotating Dodecahedron" Nothing Nothing
---     GLFW.makeContextCurrent (Just window)
--- 
---     -- Set up rotation angle state
---     angleRef <- newIORef (0.0 :: GLfloat)
--- 
---     -- Set up viewport correctly using Position and Size constructors.
---     GL.viewport $= (GL.Position 0 0, GL.Size 640 480)
--- 
---     -- Correctly set the matrix mode.
---     GL.matrixMode $= GL.Modelview
--- 
---     -- Set up perspective projection manually.
---     let aspectRatio = fromIntegral (640 / fromIntegral 480)
---     let fovY = pi / 4 -- Field of view in Y direction in radians.
---     
---     let nearPlane = 0.1 
---         farPlane = 100
---     
---     let top = nearPlane * tan(fovY / 2)
---         right = top * aspectRatio
---         
---     -- Set up a perspective projection matrix manually.
---     GL.frustum (-right) right (-top) top nearPlane farPlane
---     
---     -- Move the camera back so we can see the object.
---     GL.loadIdentity
---     GL.translate $ Vector3 0 0 (-5)
--- 
---     -- Set clear color and shading model.
---     GL.clearColor $= GL.Color4 0.2 0.2 0.2 1
---     GL.shadeModel $= GL.Smooth
--- 
---     -- Main loop.
---     let loop = do
---             modifyIORef angleRef (+0.01)
--- 
---             -- Clear the screen and depth buffer.
---             GL.clear [GL.ColorBuffer]
---             GL.loadIdentity
---             
---             angle <- readIORef angleRef
---             
---             -- Move back and rotate.
---             GL.translate $ Vector3 (0::GLfloat) (0::GLfloat) (-5)
---             GL.rotate angle $ Vector3 (0::GLfloat) (1::GLfloat) (0::GLfloat)
--- 
---             drawDodecahedron
--- 
---             GLFW.swapBuffers window
---             
---             GLFW.pollEvents
--- 
---             shouldClose <- GLFW.windowShouldClose window
---             unless shouldClose loop
--- 
---     loop
--- 
---     GLFW.destroyWindow window
---     GLFW.terminate
